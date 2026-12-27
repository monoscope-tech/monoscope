import subprocess
import unittest
from pathlib import Path
from urllib.parse import parse_qs, urlsplit

ROOT = Path(__file__).resolve().parents[1]


class GitHubApp(unittest.TestCase):
    def test_registration_defaults(self):
        self.assertIn("GITHUB_APP_NAME=monoscope-bot\n", (ROOT / ".env.example").read_text())
        url = subprocess.check_output(
            ["python3", "scripts/github-app.py", "https://example.org/", "example-org"], cwd=ROOT, text=True
        )
        parsed = urlsplit(url.strip())
        self.assertEqual(parsed.path, "/organizations/example-org/settings/apps/new")
        query = parse_qs(parsed.query)
        self.assertCountEqual(query["events[]"], [
            "push", "pull_request", "issue_comment", "pull_request_review", "pull_request_review_comment", "pull_request_review_thread"
        ])
        self.assertEqual(query["pull_requests"], ["write"])
        self.assertEqual(query["checks"], ["write"])
        self.assertEqual(query["deployments"], ["read"])
        self.assertEqual(query["webhook_url"], ["https://example.org/webhook/github"])
        self.assertEqual(query["callback_urls[]"], ["https://example.org/github/callback"])
        self.assertNotIn("webhook_secret", query)


if __name__ == "__main__":
    unittest.main()
