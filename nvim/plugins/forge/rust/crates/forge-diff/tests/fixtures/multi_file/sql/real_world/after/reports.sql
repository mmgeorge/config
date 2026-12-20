CREATE FUNCTION tide.classify(metres numeric, limits tide.thresholds)
RETURNS tide.alarm
LANGUAGE sql
IMMUTABLE
PARALLEL SAFE
AS $classify$
    SELECT CASE
        WHEN metres IS NULL THEN 'unknown'::tide.alarm
        WHEN metres >= (limits).critical THEN 'critical'::tide.alarm
        WHEN metres >= (limits).warning THEN 'warning'::tide.alarm
        ELSE 'normal'::tide.alarm
    END;
$classify$;

CREATE FUNCTION tide.classify_reading(observation tide.reading, gauge tide.station)
RETURNS tide.alarm
LANGUAGE sql
IMMUTABLE
PARALLEL SAFE
AS $classify$
    SELECT tide.classify(
        (observation).height,
        ROW((gauge).warning, (gauge).critical)::tide.thresholds
    );
$classify$;

-- An absent sample and an explicit offline observation have different causes.
CREATE FUNCTION tide.gaps(
    from_time timestamptz,
    until_time timestamptz,
    include_offline boolean DEFAULT true
)
RETURNS TABLE (station tide.station_code, expected_at timestamptz, reason text)
LANGUAGE sql
STABLE
AS $gaps$
    SELECT s.code, tick.at_time,
           CASE WHEN r.code IS NULL THEN 'missing' ELSE 'offline' END
    FROM tide.station AS s
    CROSS JOIN LATERAL generate_series(
        from_time, until_time, make_interval(mins => s.interval_minutes)
    ) AS tick(at_time)
    LEFT JOIN tide.reading AS r ON r.code = s.code AND r.observed_at = tick.at_time
    WHERE s.enabled
      AND s.sensors @> ARRAY['tide']
      AND tick.at_time < until_time
      AND (r.code IS NULL OR (include_offline AND r.quality = 'offline'))
    ORDER BY tick.at_time, s.code;
$gaps$;

-- Use current limits even when replaying an earlier storm.
CREATE VIEW tide.timeline AS
SELECT r.code,
       s.name,
       r.observed_at,
       r.height,
       r.quality,
       tide.classify_reading(r, s) AS alarm,
       r.height - lag(r.height) OVER station_history AS change_metres,
       r.observed_at - lag(r.observed_at) OVER station_history AS since_previous,
       make_interval(mins => s.interval_minutes) AS cadence
FROM tide.reading AS r
JOIN tide.station AS s ON s.code = r.code
WINDOW station_history AS (PARTITION BY r.code ORDER BY r.observed_at);

CREATE VIEW tide.current_conditions AS
SELECT s.code,
       s.name,
       s.enabled,
       s.maintenance,
       latest.observed_at,
       latest.height,
       latest.quality,
       coalesce(latest.alarm, 'unknown') AS alarm,
       measured.height AS last_measured_height,
       measured.observed_at AS last_measured_at
FROM tide.station AS s
LEFT JOIN LATERAL (
    SELECT observed_at, height, quality, alarm
    FROM tide.timeline AS t
    WHERE t.code = s.code
    ORDER BY observed_at DESC
    LIMIT 1
) AS latest ON true
LEFT JOIN LATERAL (
    SELECT height, observed_at
    FROM tide.reading AS r
    WHERE r.code = s.code AND r.is_measured
    ORDER BY observed_at DESC
    LIMIT 1
) AS measured ON true;

CREATE MATERIALIZED VIEW tide.daily_summary AS
SELECT t.code,
       (t.observed_at AT TIME ZONE n.time_zone)::date AS local_day,
       count(*) AS samples,
       count(*) FILTER (WHERE quality = 'estimated') AS estimates,
       count(*) FILTER (WHERE quality = 'offline') AS outages,
       count(*) FILTER (WHERE alarm IN ('warning', 'critical')) AS elevated,
       max(height) FILTER (WHERE quality = 'measured') AS peak_measured,
       round(avg(height), 3) AS mean_height
FROM tide.timeline AS t
CROSS JOIN tide.network AS n
GROUP BY t.code, (t.observed_at AT TIME ZONE n.time_zone)::date
WITH NO DATA;

CREATE UNIQUE INDEX daily_summary_key ON tide.daily_summary (code, local_day);
