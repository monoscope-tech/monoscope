"""Kit v4. Never create subscribers or update their subscription status."""
import json
import os
from urllib.parse import urlencode
from urllib.request import Request, urlopen

from messages import MESSAGES, email

SIGNUP_FORM = 5502985
LEGACY = 1551852
TEMPLATE = 3340052
PREFIX = "Monoscope activation / "


def api(path, method="GET", **body):
    request = Request("https://api.kit.com/v4/" + path,
                      data=json.dumps(body).encode() if method != "GET" else None,
                      headers={"X-Kit-Api-Key": os.environ["KIT_API_KEY"], "Content-Type": "application/json"},
                      method=method)
    with urlopen(request, timeout=30) as response:
        return json.load(response)


def pages(path, key, **params):
    params["per_page"] = 100
    while True:
        result = api(path + "?" + urlencode(params))
        yield from result[key]
        if not result["pagination"]["has_next_page"]:
            return
        params["after"] = result["pagination"]["end_cursor"]


def sequences(prepare=False):
    found = {}
    for seq in pages("sequences", "sequences"):
        if seq["name"].startswith(PREFIX):
            stage = seq["name"][len(PREFIX):]
            if stage in found:
                raise ValueError("Duplicate sequence for " + stage)
            found[stage] = seq
    for stage in MESSAGES:
        if stage not in found:
            if not prepare:
                raise ValueError("Missing sequence for " + stage)
            found[stage] = api("sequences", "POST", name=PREFIX + stage, active=False,
                               repeat=False, hold=False, email_template_id=TEMPLATE,
                               email_address="hello@monoscope.tech")["sequence"]
        seq = found[stage]
        path = f"sequences/{seq['id']}/emails"
        emails = api(path + "?include_content=true")["emails"]
        if not emails and prepare and not seq["active"] and not seq["subscriber_count"]:
            api(path, "POST", **email(stage), delay_unit="days", delay_value=0,
                email_template_id=TEMPLATE, published=False)
            emails = api(path + "?include_content=true")["emails"]
        expected = dict(email(stage), delay_value=0, email_template_id=TEMPLATE)
        if (seq["repeat"] or len(emails) != 1
                or any(emails[0][key] != value for key, value in expected.items())):
            raise ValueError("Check sequence content for " + stage)
        if not prepare and not (seq["active"] and emails[0]["published"]):
            raise ValueError("Inactive sequence for " + stage)
    return found


def subscribers(since, cutover):
    # Existing subscribers must already belong to onboarding. Future signups come
    # directly from the dashboard form, independent of the paused legacy sequence.
    legacy = pages(f"sequences/{LEGACY}/subscribers", "subscribers", status="active", added_after=since)
    result = {s["email_address"].lower(): s for s in legacy if s["state"] == "active"}
    if cutover:
        fresh = pages(f"forms/{SIGNUP_FORM}/subscribers", "subscribers", status="active", added_after=cutover)
        for s in fresh:
            if s["state"] == "active":
                result.setdefault(s["email_address"].lower(), s)
    return result


def enroll(sequence, subscriber):
    return api(f"sequences/{sequence}/subscribers/{subscriber}", "POST")
