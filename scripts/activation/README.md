# Hosted activation

The main Monoscope server runs a supervised refresh every 15 minutes. Consumer replicas skip it. The deployment must set ENABLE_HOSTED_ACTIVATION=true, ENVIRONMENT=prod and HOST_URL=https://app.monoscope.tech/. Leave the flag unset on self-hosted installs. The job checks that TELEMETRY_API_KEY is an active Past3 ingest-only key before reading the cohort. Project plans do not enable this feature.

Past3's **Project activation** custom dashboard is shared with Everyone in that project. The job publishes counts and project IDs with setup stages over OTLP. It excludes user addresses, project names and credentials. The cohort covers active projects created within 30 days. Seven-day activation and next-day returns use recorded milestones. Current traffic includes qualifying logs and spans from before tracking began.

## Email handoff

The dashboard runs without ACTIVATION_CUTOVER. Keep that value unset until delivery history is ready. Kit signup and contact sync use the existing CONVERTKIT_API_KEY. The delivery job uses KIT_API_KEY for Kit v4. Keep the legacy sequence paused.

1. Verify the dashboard feed. Stop the prior sender and wait for any active run to finish.
2. Copy every prior delivery reservation into projects.activation_deliveries, including unconfirmed attempts. Compare subscriber, action, UTC stamp and confirmation state against the original before enabling delivery.
3. Set ACTIVATION_CUTOVER to the original UTC timestamp with offset. Only set ACTIVATION_RECOVER=true for approved recovery outreach. Existing owners qualify once during days 3–30. Current subscription and setup state are rechecked before delivery.
4. Unset ACTIVATION_CUTOVER to pause sends. Reconcile any unconfirmed deliveries against Kit before retrying. Never restart an older sender with stale history.

## Verification

Run the following against an empty disposable local database with the projects schema and migration 0342 applied. Tests roll back their changes. The image generates OTLP types from the repository protos. Outside the image install psycopg2-binary and opentelemetry-proto in a virtual environment.

```sh
ACTIVATION_TEST_URL=postgresql://localhost/activation_test python3 -B -m unittest discover -s scripts/activation
```
