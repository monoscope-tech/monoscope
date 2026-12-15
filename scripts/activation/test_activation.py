import unittest
from datetime import datetime, timezone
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


class Delivery(unittest.TestCase):
    def setUp(self):
        conn = a.connect("ACTIVATION_TEST_URL")
        self.addCleanup(conn.close)
        conn.autocommit = False
        self.db = conn.cursor()
        self.db.execute("DELETE FROM projects.activation_deliveries WHERE subscriber=19")
        self.addCleanup(conn.rollback)

    def test_only_one_worker_claims_each_interval(self):
        self.db.execute("DELETE FROM projects.activation_refresh")
        self.assertTrue(a.claim(self.db))
        self.assertFalse(a.claim(self.db))
        self.db.execute("UPDATE projects.activation_refresh SET started_at=now()-interval '16 minutes'")
        self.assertTrue(a.claim(self.db))

    def test_recheck_before_recovery_and_deduplicate_uncertain_delivery(self):
        def run():
            a.send(self.db, None, [PROJECT], NOW, NOW, True)

        def lookup(path):
            return dict(sequence=dict(active=False)) if path.startswith('sequences/') else dict(subscriber=OWNER)

        with (patch.object(a.kit, 'api', side_effect=lookup),
              patch.object(a.kit, 'sequences', return_value={'start': {'id': 42}}),
              patch.object(a.kit, 'subscribers', return_value={PROJECT['recipient']: OWNER}),
              patch.object(a, 'projects', return_value=[PROJECT.copy()]),
              patch.object(a, 'traffic', return_value=True) as traffic,
              patch.object(a.kit, 'enroll', side_effect=TimeoutError) as send):
            run()
            send.assert_not_called()
            traffic.return_value = False
            with self.assertRaises(TimeoutError):
                run()
            run()
            send.assert_called_once_with(42, OWNER['id'])
            self.db.execute("SELECT confirmed FROM projects.activation_deliveries WHERE subscriber=19")
            self.assertEqual(self.db.fetchall(), [(False,)])

    def test_welcome_skips_progressed_and_unsubscribed_signups(self):
        new = dict(OWNER, added_at=NOW.isoformat())
        with (patch.object(a.kit, 'sequences', return_value={'welcome': {'id': 42}}),
              patch.object(a.kit, 'api') as lookup,
              patch.object(a.kit, 'subscribers', return_value={PROJECT['recipient']: new}),
              patch.object(a.kit, 'enroll') as send):
            lookup.return_value = dict(sequence=dict(active=False), subscriber=new)
            a.send(self.db, None, [dict(PROJECT, installed=True)], NOW, NOW-a.DAY, False)
            send.assert_not_called()
            lookup.return_value['subscriber'] = dict(new, state='cancelled')
            a.send(self.db, None, [], NOW, NOW-a.DAY, False)
            send.assert_not_called()
            lookup.return_value['subscriber'] = new
            for _ in range(2):
                a.send(self.db, None, [], NOW, NOW-a.DAY, False)
            send.assert_called_once_with(42, new['id'])

    def test_active_fixed_drip_blocks_cutover(self):
        with patch.object(a.kit, 'api', return_value=dict(sequence=dict(active=True))):
            with self.assertRaisesRegex(RuntimeError, 'Legacy'):
                a.send(self.db, None, [], NOW, NOW, False)
