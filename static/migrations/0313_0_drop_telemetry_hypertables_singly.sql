-- 0313 drops these in one statement, which TimescaleDB 2.22 (the review VMs' build) refuses ("cannot drop a
-- hypertable along with other objects"), halting every fresh migration there. This sorts before it and drops
-- them one statement each, so 0313 finds nothing left; where 0313 already ran, every statement is a no-op.
DROP MATERIALIZED VIEW IF EXISTS telemetry.metrics_hourly;
DROP TABLE IF EXISTS public.otel_logs_and_spans CASCADE;
DROP TABLE IF EXISTS public.otel_metrics CASCADE;
DROP TABLE IF EXISTS telemetry.metrics CASCADE;
DROP TABLE IF EXISTS apis.request_dumps CASCADE;
