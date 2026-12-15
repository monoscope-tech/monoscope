import os
import unittest
from unittest.mock import patch

import activation as a
from test_activation import PROJECT, NOW


class Hosted(unittest.TestCase):
    def test_self_hosted_never_connects(self):
        cloud = dict(HOST_URL="https://app.monoscope.tech/", ENVIRONMENT="prod", ENABLE_HOSTED_ACTIVATION="true")
        for overrides in [dict(HOST_URL="https://example.org/"), dict(ENVIRONMENT="dev"),
                          dict(ENABLE_HOSTED_ACTIVATION="false")]:
            with patch.dict(os.environ, cloud | overrides, clear=True):
                self.assertIsNone(a.hosted())

    def test_snapshot_counts_both_and_excludes_contact_details(self):
        rows = [PROJECT, dict(PROJECT, linked=True), dict(PROJECT, traffic=True),
                dict(PROJECT, linked=True, traffic=True)]
        snapshot, *projects = a.snapshot(rows, NOW)
        self.assertEqual((snapshot["projects"], snapshot["linked"], snapshot["traffic"], snapshot["both"]), (4,2,2,1))
        self.assertEqual(len(projects), 4)
        self.assertNotIn(PROJECT["recipient"], str(projects))
        self.assertNotIn(PROJECT["title"], str(projects))
