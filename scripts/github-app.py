"""Print GitHub's prefilled registration form for a new Monoscope App."""
import argparse
from urllib.parse import quote, urlencode, urlsplit

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("host", help="Monoscope's public HTTPS URL")
parser.add_argument("organization", nargs="?", help="omit for a personal registration")
args = parser.parse_args()
host = args.host.rstrip("/")
url = urlsplit(host)
if url.scheme != "https" or not url.hostname or url.username is not None or url.query or url.fragment:
    parser.error("Use a public HTTPS URL without credentials, query or fragment")

owner = "/organizations/" + quote(args.organization, safe="") if args.organization else ""
params = urlencode({
    "url": host,
    "callback_urls[]": host + "/github/callback",
    "request_oauth_on_install": "true",
    "webhook_active": "true",
    "webhook_url": host + "/webhook/github",
    "members": "read", "issues": "read", "contents": "write", "pull_requests": "write", "checks": "write", "deployments": "read",
    "events[]": ["push", "pull_request", "issue_comment", "pull_request_review",
                 "pull_request_review_comment", "pull_request_review_thread"],
}, doseq=True)
print(f"https://github.com{owner}/settings/apps/new?{params}")
