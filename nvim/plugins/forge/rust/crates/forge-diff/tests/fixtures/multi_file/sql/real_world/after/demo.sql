-- Run with psql -f sql/integration/demo.sql from the repository root in a fresh database.
-- All objects and sample records live inside this transaction.
\set ON_ERROR_STOP on
\encoding UTF8
BEGIN;
SET LOCAL TIME ZONE 'UTC';
\ir schema.sql
\ir intake.sql
\ir reports.sql

-- Read JSON as physical lines on the client. Control characters keep JSON
-- quotes and backslash escapes intact while the identity column preserves order.
CREATE TEMP TABLE network_lines (
    ordinal bigint GENERATED ALWAYS AS IDENTITY,
    payload text
) ON COMMIT DROP;
\copy network_lines(payload) FROM 'json/integration/network.json' WITH (FORMAT csv, DELIMITER E'\x1f', QUOTE E'\x1e')

DO $load$
DECLARE
    config jsonb;
BEGIN
    SELECT string_agg(payload, E'\n' ORDER BY ordinal)::jsonb
    INTO config
    FROM network_lines;
    CALL tide.configure(config);
END;
$load$;

CREATE TEMP TABLE gauge_feed (
    ordinal bigint GENERATED ALWAYS AS IDENTITY,
    code tide.station_code NOT NULL,
    observed_at timestamptz NOT NULL,
    height numeric,
    quality tide.quality NOT NULL
) ON COMMIT DROP;
\copy gauge_feed(code, observed_at, height, quality) FROM 'data/levels.csv' WITH (FORMAT csv, HEADER true)

DO $ingest$
DECLARE
    sample gauge_feed%ROWTYPE;
    accepted integer := 0;
BEGIN
    FOR sample IN SELECT * FROM gauge_feed ORDER BY ordinal LOOP
        IF tide.accept_reading(
            sample.code, sample.observed_at, sample.height, sample.quality
        ) THEN
            accepted := accepted + 1;
        END IF;
    END LOOP;
    RAISE NOTICE '% readings accepted', accepted;
END;
$ingest$;

REFRESH MATERIALIZED VIEW tide.daily_summary;
\ir briefing.sql

-- A technician recovers the BAY measurement from the recorder's local log.
SAVEPOINT recovered_sample;
SELECT tide.accept_reading('BAY', '2026-05-12 20:10:00+00', 2.03, 'measured');
SELECT code, observed_at, previous_height, revised_height,
       previous_quality, revised_quality
FROM tide.correction
ORDER BY id;
ROLLBACK TO SAVEPOINT recovered_sample;
ROLLBACK;
