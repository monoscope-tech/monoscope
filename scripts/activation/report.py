"""Private, offline dashboard. Only explicitly selected fields reach the browser."""
import json
from html import escape
from pathlib import Path

from messages import MESSAGES, email


def render(folder, rows, now, send, pending):
    columns = ("id", "title", "created_at", "payment_plan", "installed", "linked", "traffic",
               "prompt_copied_at", "setup_pr_requested_at", "first_traffic_at", "returned_next_day_at",
               "activated_in_seven_days", "stage", "reason", "action")
    safe = [{k: p[k] for k in columns} for p in rows]
    drafts = []
    for stage in MESSAGES:
        msg = email(stage)
        body = msg["content"].replace('{{ subscriber.first_name | strip | default: &quot;there&quot; }}', 'Alex')
        drafts.append(f'<details id="{stage}"><summary>{escape(msg["subject"])}</summary>'
                      f'<article><small>{escape(msg["preview_text"])}</small>{body}</article></details>')
    page = Path(__file__).with_name("report.html").read_text()
    page = (page.replace("@stamp", now.strftime("%d %b %Y · %H:%M UTC"))
            .replace("@mode", "Delivery enabled" if send else "Preview only")
            .replace("@pending", str(pending)).replace("@messages", "".join(drafts))
            .replace("@snapshot", json.dumps([now.isoformat(), safe]).replace("<", r"\u003c")))
    temp = folder / "index.tmp"
    temp.write_text(page)
    temp.replace(folder / "index.html")
