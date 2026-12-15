import sqlite3
import tempfile
import unittest
from datetime import datetime, timezone
from pathlib import Path
from unittest.mock import patch

import activation as a

NOW = datetime.now(timezone.utc)
OWNER = dict(id=19, email_address='member@example.test', state='active', added_at=(NOW-6*a.DAY).isoformat())
PROJECT = dict(id='00000000-0000-0000-0000-000000000001', title='</script><img src=x>', payment_plan='Free',
               recipient=OWNER['email_address'], created_at=OWNER['added_at'], installed=False, linked=False,
               traffic=False, usage=False, status=None, ready=False, github_linked_at=None, first_traffic_at=None,
               setup_pr_requested_at=None, prompt_copied_at=None, returned_next_day_at=None, activated_in_seven_days=False)


class Activation(unittest.TestCase):
    def test_setup_progress_and_exclusions(self):
        def next_action(changes, sub=OWNER, history=None, legacy=False):
            return a.plan(dict(PROJECT, **changes), sub, history or {}, NOW,
                          NOW if legacy else NOW-7*a.DAY, True)[0]

        linked = dict(installed=True, linked=True)
        self.assertEqual(next_action({}), 'start')
        self.assertEqual(next_action(dict(installed=True)), 'choose')
        self.assertEqual(next_action(linked), 'instrument')
        self.assertIsNone(next_action(dict(linked, status='testing')))
        self.assertIsNone(next_action(dict(linked, prompt_copied_at=NOW.isoformat())))
        ready = dict(linked, ready=True, setup_changed=NOW.isoformat())
        earlier = {step: NOW-2*a.DAY for step in ('welcome', 'start', 'choose', 'instrument')}
        self.assertEqual(next_action(ready, history=earlier), 'review')
        self.assertEqual(next_action(dict(traffic=True)), 'github')
        self.assertEqual(next_action(dict(ready, traffic=True)), 'explore')
        self.assertIsNone(next_action(dict(usage=True)))
        self.assertIsNone(next_action(dict(github_linked_at=NOW.isoformat())))
        self.assertIsNone(next_action({}, sub=None))
        self.assertIsNone(next_action({}, sub=dict(OWNER, state='cancelled')))
        self.assertIsNone(next_action(linked, history={'choose': NOW}))
        self.assertIsNone(next_action(linked, history={'instrument': NOW-3*a.DAY}))
        self.assertIsNone(next_action(linked, legacy=True, history={'choose': NOW-3*a.DAY}))
        self.assertIsNone(next_action(dict(traffic=True), legacy=True))
        self.assertEqual(next_action(linked, legacy=True), 'instrument')

    def test_recheck_before_recovery_and_deduplicate_uncertain_delivery(self):
        with tempfile.TemporaryDirectory() as d:
            folder = Path(d)
            (folder/'cutover').write_text(NOW.isoformat())
            def run():
                a.run(folder, send=True, recover=True)
            def lookup(path):
                return dict(sequence=dict(active=False)) if path.startswith('sequences/') else dict(subscriber=OWNER)
            with (patch.object(a.kit, 'api', side_effect=lookup),
                  patch.object(a.kit, 'sequences', return_value={'start': {'id': 42}}),
                  patch.object(a, 'scan', side_effect=lambda *_: ([PROJECT.copy()], {PROJECT['recipient']: OWNER})),
                  patch.object(a, 'projects', return_value=[PROJECT.copy()]),
                  patch.object(a, 'traffic', return_value=True) as traffic,
                  patch.object(a.kit, 'enroll', side_effect=TimeoutError) as send):
                run()
                send.assert_not_called()
                page = (folder/'index.html').read_text()
                self.assertNotIn(PROJECT['recipient'], page)
                self.assertNotIn(PROJECT['title'], page)
                traffic.return_value = False
                with self.assertRaises(TimeoutError):
                    run()
                run()
                send.assert_called_once_with(42, OWNER['id'])
                with sqlite3.connect(folder/'delivery.sqlite') as db:
                    self.assertEqual(db.execute('SELECT confirmed FROM deliveries').fetchall(), [(0,)])

    def test_welcome_skips_progressed_and_unsubscribed_signups(self):
        new = dict(OWNER, added_at=NOW.isoformat())
        with (tempfile.TemporaryDirectory() as d,
              patch.object(a.kit, 'sequences', return_value={'welcome': {'id': 42}}),
              patch.object(a.kit, 'api') as lookup, patch.object(a, 'scan') as scan,
              patch.object(a.kit, 'enroll') as send):
            folder = Path(d)
            (folder/'cutover').write_text((NOW-a.DAY).isoformat())
            scan.return_value = ([dict(PROJECT, installed=True)], {PROJECT['recipient']: new})
            lookup.return_value = dict(sequence=dict(active=False), subscriber=new)
            a.run(folder, send=True)
            send.assert_not_called()
            scan.return_value = ([], {PROJECT['recipient']: new})
            lookup.return_value['subscriber'] = dict(new, state='cancelled')
            a.run(folder, send=True)
            send.assert_not_called()
            lookup.return_value['subscriber'] = new
            a.run(folder, send=True)
            a.run(folder, send=True)
            send.assert_called_once_with(42, new['id'])

    def test_active_fixed_drip_blocks_cutover(self):
        with tempfile.TemporaryDirectory() as d, patch.object(a.kit, 'api', return_value=dict(sequence=dict(active=True))):
            folder = Path(d)
            (folder/'cutover').write_text(NOW.isoformat())
            with self.assertRaises(SystemExit):
                a.run(folder, send=True)


if __name__ == '__main__':
    unittest.main()
