"""One refresh of the hosted activation dashboard and optional Kit delivery."""
import os
from collections import Counter
from contextlib import closing
from datetime import datetime, timedelta, timezone
from pathlib import Path
from urllib.request import Request, urlopen

import psycopg2
from opentelemetry.proto.collector.logs.v1.logs_service_pb2 import ExportLogsServiceRequest, ExportLogsServiceResponse
import kit

PAST3 = "87576849-4941-49d3-a15d-680fef88a1a8"
DAY = timedelta(days=1)
COHORT = Path(__file__).with_name("projects.sql").read_text()


def connect(key):
    db = psycopg2.connect(os.environ[key], connect_timeout=8, options="-c statement_timeout=15000")
    db.autocommit = True
    return db


def projects(db):
    db.execute(f"SELECT coalesce(json_agg(p),'[]') FROM ({COHORT}) p")
    return db.fetchone()[0]


def traffic(tf, p):
    if p["first_traffic_at"]:
        return True
    tf.execute("""SELECT 1 FROM otel_logs_and_spans WHERE project_id=%s
              AND timestamp >= now()-interval '30 days' AND timestamp <= now()
              AND kind IN ('server','client','producer','consumer','log')
              AND coalesce(name,'') <> 'monoscope.onboarding.verify'
              AND coalesce(resource___service___name,'') <> 'telemetrygen' LIMIT 1""", (p["id"],))
    return tf.fetchone() is not None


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


def snapshot(rows, now):
    def counts(group):
        return dict(projects=len(group), linked=sum(p["linked"] for p in group),
                    traffic=sum(p["traffic"] for p in group),
                    both=sum(p["linked"] and p["traffic"] for p in group))

    def week(i):
        return counts([p for p in rows if i*7*DAY <= now-time(p["created_at"]) < (i+1)*7*DAY])

    yield dict(event="summary", **counts(rows),
               **{prefix+k:v for prefix,i in [("week_",0),("prior_",1)] for k,v in week(i).items()},
               installed=sum(p["installed"] for p in rows),
               choose=sum(stage(p)=="choose" for p in rows),
               ready=sum(stage(p)=="review" for p in rows),
               instrument=sum(stage(p)=="instrument" for p in rows),
               neither=sum(not p["linked"] and not p["traffic"] for p in rows),
               returned=sum(bool(p["returned_next_day_at"]) for p in rows),
               seven=sum(p["activated_in_seven_days"] for p in rows))
    for p in rows:
        yield dict(event="project", project=p["id"], created=p["created_at"][:10],
                   stage={"choose":"Choose repository", "start":"Connect GitHub", "github":"Connect GitHub",
                          "verify":"Verify app data", "review":"Review setup PR", "waiting":"PR in progress",
                          "instrument":"Add telemetry", "explore":"Explore traces"}[stage(p)],
                   github="Linked" if p["linked"] else "Installed" if p["installed"] else "No",
                   data="Yes" if p["traffic"] else "No")


def publish(rows, now, key):
    payload = ExportLogsServiceRequest()
    resource = payload.resource_logs.add()
    resource.resource.attributes.add(key="service.name").value.string_value = "monoscope-activation"
    scope = resource.scope_logs.add()
    for row in snapshot(rows, now):
        record = scope.log_records.add(time_unix_nano=int(now.timestamp()*1e9))
        record.body.string_value = "activation." + row["event"]
        for k, v in row.items():
            value = record.attributes.add(key=k).value
            if isinstance(v, int):
                value.int_value = v
            else:
                value.string_value = v
    req = Request("https://app.monoscope.tech/v1/logs", payload.SerializeToString(),
                  {"User-Agent":"Monoscope-Activation/1.0", "x-api-key":key, "Content-Type":"application/x-protobuf"})
    with urlopen(req, timeout=30) as response:
        if ExportLogsServiceResponse.FromString(response.read()).partial_success.rejected_log_records:
            raise RuntimeError("Activation snapshot rejected")


def history(db, sid):
    db.execute("SELECT action,stamp FROM projects.activation_deliveries WHERE subscriber=%s", (sid,))
    return dict(db.fetchall())


def deliver(db, sid, action, sequence, now):
    # Autocommit the reservation before Kit. Never repeat an ambiguous timeout.
    db.execute("""INSERT INTO projects.activation_deliveries (subscriber,action,stamp)
                  VALUES (%s,%s,%s) ON CONFLICT DO NOTHING""", (sid, action, now))
    if db.rowcount:
        kit.enroll(sequence, sid)
        db.execute("UPDATE projects.activation_deliveries SET confirmed=true WHERE subscriber=%s AND action=%s",
                   (sid, action))


def send(db, tf, rows, now, cutover, recover):
    if kit.api(f"sequences/{kit.LEGACY}")["sequence"]["active"]:
        raise RuntimeError("Legacy sequence still active")
    sequences = kit.sequences()
    members = kit.subscribers((now - 31 * DAY).isoformat(), max(cutover, now - 15 * DAY).isoformat())
    counts = Counter(p["recipient"] for p in rows)
    progressed = {p["recipient"] for p in rows if stage(p) != "start"}
    for address, sub in members.items():
        if address in progressed or counts[address] > 1:
            continue
        if time(sub["added_at"]) >= max(cutover, now - DAY) and not history(db, sub["id"]):
            live = kit.api(f"subscribers/{sub['id']}")["subscriber"]
            if live["state"] == "active" and live["email_address"].lower() == address:
                deliver(db, sub["id"], "welcome", sequences["welcome"]["id"], now)
    for p in rows:
        sub = members.get(p["recipient"])
        if not sub or counts[p["recipient"]] != 1:
            continue
        prior = history(db, sub["id"])
        action, _ = plan(p, sub, prior, now, cutover, recover)
        if not action:
            continue
        live = kit.api(f"subscribers/{sub['id']}")["subscriber"]
        if live["email_address"].lower() != p["recipient"] or live["state"] != "active":
            continue
        current = next((r for r in projects(db) if r["id"] == p["id"]), None)
        if not current or current["recipient"] != p["recipient"]:
            continue
        current["traffic"] = traffic(tf, current)
        if plan(current, sub, prior, now, cutover, recover)[0] == action:
            deliver(db, sub["id"], action, sequences[action]["id"], now)


def claim(db):
    # Session locks cannot survive transaction pooling. Claim the interval atomically.
    db.execute("""INSERT INTO projects.activation_refresh (started_at) VALUES (now())
                  ON CONFLICT (singleton) DO UPDATE SET started_at=now()
                  WHERE projects.activation_refresh.started_at <= now()-interval '15 minutes'""")
    return bool(db.rowcount)


def hosted():
    if (os.getenv("HOST_URL") != "https://app.monoscope.tech/" or
            os.getenv("ENABLE_HOSTED_ACTIVATION","").lower() != "true" or
            os.getenv("ENVIRONMENT","").lower() != "prod"):
        return
    key = os.environ["TELEMETRY_API_KEY"]
    with closing(connect("DATABASE_URL")) as conn, conn.cursor() as db:
        db.execute("""SELECT 1
                      FROM projects.project_api_keys WHERE project_id=%s AND key_prefix=%s
                      AND key_scope='ingest' AND active AND deleted_at IS NULL""", (PAST3, key))
        if not db.fetchone():
            raise RuntimeError("Expected Past3 ingest key")
        if not claim(db):
            return
        with closing(connect("TIMEFUSION_PG_URL")) as tfconn, tfconn.cursor() as tf:
            now = datetime.now(timezone.utc)
            rows = projects(db)
            for p in rows:
                p["traffic"] = traffic(tf, p)
            publish(rows, now, key)
            if cutover := os.getenv("ACTIVATION_CUTOVER"):
                send(db, tf, rows, now, time(cutover), os.getenv("ACTIVATION_RECOVER") == "true")


if __name__ == "__main__":
    hosted()
