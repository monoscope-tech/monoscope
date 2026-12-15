"""Generate a private activation report. Delivery requires an explicit cutover and --send."""
import argparse
import fcntl
import json
import os
import sqlite3
import subprocess
from collections import Counter
from contextlib import closing
from datetime import datetime, timedelta, timezone
from pathlib import Path
from urllib.parse import parse_qsl, unquote, urlsplit
from uuid import UUID

import kit

ROOT = Path(__file__).parent
DAY = timedelta(days=1)


def query(sql, source="DATABASE_URL"):
    db = urlsplit(os.environ[source])
    env = dict(PATH=os.environ["PATH"], PGHOST=db.hostname, PGPORT=str(db.port or 5432),
               PGUSER=unquote(db.username), PGPASSWORD=unquote(db.password or ""),
               PGDATABASE=unquote(db.path[1:]), PGCONNECT_TIMEOUT="8",
               PGSSLMODE=dict(parse_qsl(db.query)).get("sslmode", "prefer"))
    return subprocess.run(["psql", "-XqAt", "-v", "ON_ERROR_STOP=1"], env=env, text=True,
                          input="BEGIN READ ONLY; SET LOCAL statement_timeout='15s'; " + sql + "; ROLLBACK;",
                          capture_output=True, check=True, timeout=25).stdout.strip()


def projects():
    sql = (ROOT / "projects.sql").read_text()
    return json.loads(query(f"SELECT coalesce(json_agg(p),'[]') FROM ({sql}) p"))


def traffic(p):
    if p["first_traffic_at"]:
        return True
    # The hourly milestone may lag the next email. TimeFusion includes unflushed data
    # on single-project reads. A query failure aborts delivery.
    pid = UUID(p["id"])
    sql = f"""SELECT 1 FROM otel_logs_and_spans WHERE project_id='{pid}'
              AND timestamp >= now()-interval '30 days' AND timestamp <= now()
              AND kind IN ('server','client','producer','consumer','log')
              AND coalesce(name,'') <> 'monoscope.onboarding.verify'
              AND coalesce(resource___service___name,'') <> 'telemetrygen' LIMIT 1"""
    return query(sql, "TIMEFUSION_PG_URL") == "1"


def stage(p):
    if p["installed"] and not p["linked"]:
        return "choose"
    if p["traffic"]:
        return "explore" if p["linked"] else "github"
    if p["usage"]:
        return "verify"
    if not p["linked"]:
        return "start"
    if p["ready"]:
        return "review"
    return "waiting" if p["status"] not in (None, "failed") else "instrument"


def time(value):
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


def plan(p, subscriber, history, now, cutover, recover):
    action = stage(p)
    if not p.get("recipient") or not subscriber or subscriber["state"] != "active":
        return None, "No eligible owner"
    if action not in kit.MESSAGES:
        return None, "Waiting for setup" if action == "waiting" else "Check usage"
    if p["github_linked_at"] and not p["linked"]:
        return None, "Disconnected"
    created = time(p["created_at"])
    legacy = created < cutover
    if legacy and (not recover or history or p["traffic"] or p["usage"]):
        return None, "Outside recovery"
    if legacy and now - created < 3 * DAY:
        return None, "Recovery grace period"
    if not legacy and now - created > 14 * DAY:
        return None, "Window closed"
    if action == "review" and now - time(p["setup_changed"]) > 7 * DAY:
        return None, "Check PR status"
    if action in history:
        return None, "Already covered"
    if history and now - max(history.values()) < DAY:
        return None, "24h cooldown"
    if now - max(created, time(subscriber["added_at"])) < DAY and action not in ("review", "explore"):
        return None, "Setup grace period"
    if action == "instrument" and p["prompt_copied_at"] and now - time(p["prompt_copied_at"]) < DAY:
        return None, "Prompt just copied"
    return action, "Recovery" if legacy else "Next step"


def scan(now, cutover):
    members = kit.subscribers((now - 31 * DAY).isoformat(), cutover)
    rows = projects()
    counts = Counter(p["recipient"] for p in rows)
    for p in rows:
        p["traffic"] = traffic(p)
        if counts[p["recipient"]] > 1:
            p["recipient"] = None
    return rows, members


def history(db, sid):
    return {action: time(stamp) for action, stamp in db.execute(
        "SELECT action,stamp FROM deliveries WHERE subscriber=?", (sid,))}


def deliver(db, sid, action, sequence, now):
    # Commit the reservation before external I/O. Timeout is ambiguous, never retry it blindly.
    with db:
        inserted = db.execute("INSERT OR IGNORE INTO deliveries VALUES (?,?,?,0)",
                              (sid, action, now.isoformat())).rowcount
    if inserted:
        kit.enroll(sequence, sid)
        with db:
            db.execute("UPDATE deliveries SET confirmed=1 WHERE subscriber=? AND action=?", (sid, action))


def run(folder, send=False, recover=False):
    folder.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (folder / ".lock").open("a") as lock, closing(sqlite3.connect(folder / "delivery.sqlite")) as db:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        refresh(db, folder, send, recover)


def refresh(db, folder, send, recover):
    from report import render
    now = datetime.now(timezone.utc)
    config = folder / "cutover"
    if send and (not config.exists() or kit.api(f"sequences/{kit.LEGACY}")["sequence"]["active"]):
        raise SystemExit("Delivery requires a cutover timestamp and paused legacy sequence.")
    cutover = time(config.read_text().strip()) if config.exists() else now
    sequences = kit.sequences() if send else {}
    db.execute("""CREATE TABLE IF NOT EXISTS deliveries (
        subscriber INTEGER, action TEXT, stamp TEXT, confirmed INTEGER, PRIMARY KEY(subscriber,action))""")
    rows, members = scan(now, max(cutover, now - 15 * DAY).isoformat() if send else None)
    for p in rows:
        sub = members.get(p["recipient"])
        prior = history(db, sub["id"]) if sub else {}
        action, reason = plan(p, sub, prior, now, cutover, recover)
        p.update(stage=stage(p), reason=reason, action=action)
    if send:
        progressed = {p["recipient"] for p in rows if p["stage"] != "start"}
        for address, sub in members.items():
            if address in progressed:
                continue
            if time(sub["added_at"]) >= max(cutover, now - DAY) and not history(db, sub["id"]):
                live = kit.api(f"subscribers/{sub['id']}")["subscriber"]
                if live["state"] == "active" and live["email_address"].lower() == sub["email_address"].lower():
                    deliver(db, sub["id"], "welcome", sequences["welcome"]["id"], now)
        for p in rows:
            if not p["action"]:
                continue
            current = next((r for r in projects() if r["id"] == p["id"]), None)
            if not current or current["recipient"] != p["recipient"]:
                p.update(action=None, reason="Ownership changed")
                continue
            sub = members[p["recipient"]]
            live = kit.api(f"subscribers/{sub['id']}")["subscriber"]
            if live["email_address"].lower() != p["recipient"] or live["state"] != "active":
                p.update(action=None, reason="Subscription changed")
                continue
            current["traffic"] = traffic(current)
            action, reason = plan(current, sub, history(db, sub["id"]), now, cutover, recover)
            p.update(current, stage=stage(current), reason=reason)
            if action == p["action"]:
                deliver(db, sub["id"], action, sequences[action]["id"], now)
                p.update(reason="Enrolled", action=None)
            else:
                p.update(reason="Progress changed", action=None)
    render(folder, rows, now, send, db.execute("SELECT COUNT(*) FROM deliveries WHERE NOT confirmed").fetchone()[0])
    print("Projects", len(rows), "stages", dict(Counter(p["stage"] for p in rows)),
          "eligibility", dict(Counter(p["reason"] for p in rows)))


if __name__ == "__main__":
    os.umask(0o077)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--send", action="store_true")
    parser.add_argument("--recover", action="store_true")
    args = parser.parse_args()
    run(args.folder, args.send, args.recover)
