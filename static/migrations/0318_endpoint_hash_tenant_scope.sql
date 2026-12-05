-- Scope apis.endpoints uniqueness to the tenant.
--
-- The endpoint hash already encodes project_id, but the uniqueness constraint and the
-- upserts keyed on `hash` alone. `hash` is a 32-bit value, so a birthday collision between
-- two different tenants' endpoints landed on the same global-unique `hash`, and the canonical
-- upsert (ON CONFLICT (hash) DO UPDATE) then overwrote the other tenant's row. Scoping the
-- unique index to (project_id, hash) means a cross-tenant hash collision no longer collides
-- at the index, so one project can never overwrite another's endpoint.
--
-- The old index was stricter (globally unique on hash), so every existing row already
-- satisfies the weaker (project_id, hash) uniqueness; no data conflict is possible.
CREATE UNIQUE INDEX IF NOT EXISTS idx_apis_endpoints_project_id_hash ON apis.endpoints(project_id, hash);
DROP INDEX IF EXISTS apis.idx_apis_endpoints_hash;
