# Activation operator

This private operator runs outside the customer app. It requires Python 3.11+, psql on PATH, a Kit v4 key in KIT_API_KEY, and connection URLs in DATABASE_URL and TIMEFUSION_PG_URL. Use read-only credentials. It does not create subscribers, alter subscription status or write to the product databases.

Run from the repository root with a stable private directory outside the checkout.

```sh
python3 -B -m unittest discover -s scripts/activation
python3 -B scripts/activation/activation.py "$HOME/Library/Application Support/Monoscope/Activation" --recover
```

Open index.html locally. It contains project names and IDs. Keep this directory private. The recovery filter previews eligible owners. No address or credential goes into the page. A failed data read keeps the last snapshot, so check the UTC timestamp. Seven-day activation uses recorded milestones only. Current setup uses live connections and real logs and spans, including those that predate milestone tracking.

## Delivery

Without --send, every run is read-only except the local report and delivery database. Use one scheduler and one persistent directory. Keep the delivery database across upgrades.

1. Prepare empty, inactive Kit sequences with `cd scripts/activation && python3 -B -c 'import kit; kit.sequences(prepare=True)'`. Inspect the messages in Kit and confirm no subscribers or external automations are attached. Never publish an immediate email to a populated sequence.
2. With explicit sending approval, publish each replacement on its empty sequence and activate those sequences. Preserve the old welcome draft. Pause the old sequence, record the UTC transition time in the file named cutover (ISO 8601 with offset), and check the dashboard signup form (5502985). New signups come directly from this form, independently of the paused sequence.
3. Run with --send for new owners. Include --recover only when existing-project outreach is authorized. The first message uses new intake subscriptions after cutover. Subsequent actions use the current active owner, subscription state and project progress. Older inactive projects aged 3–30 days receive at most one recovery message. No implied consent is inferred from project membership alone.
4. To stop, remove --send. Do not automatically resume the legacy sequence because queued emails may then be released. A transport failure after a reservation leaves confirmed=0. Check sequence membership in Kit before reconciling that reservation. Never delete the ledger to retry a batch.
