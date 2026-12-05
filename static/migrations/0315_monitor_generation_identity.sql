-- A recreated monitor must never accept a reading from the deleted row's lifetime.
ALTER TABLE monitors.query_monitors
  ALTER COLUMN evaluation_generation DROP DEFAULT,
  ALTER COLUMN evaluation_generation TYPE uuid USING gen_random_uuid(),
  ALTER COLUMN evaluation_generation SET DEFAULT gen_random_uuid();
