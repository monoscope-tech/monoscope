-- Telemetry is stored in TimeFusion only (#1130); nothing reads or writes these Postgres copies, which are
-- empty on prod. Dropping a hypertable drops its chunks and its compression/retention jobs; CASCADE takes the
-- views built over them (apis.endpoint_request_stats is a materialized view on prod, a plain one elsewhere).
DROP MATERIALIZED VIEW IF EXISTS telemetry.metrics_hourly;
DROP TABLE IF EXISTS public.otel_logs_and_spans, public.otel_metrics, telemetry.metrics, apis.request_dumps CASCADE;
