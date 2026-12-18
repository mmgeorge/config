-- Keep disabled stations visible to the duty officer.
SELECT code, name, observed_at, height, alarm, last_measured_at, maintenance
FROM tide.current_conditions
ORDER BY enabled DESC, alarm DESC, code;

-- A continuous episode ends on a normal or offline reading or a missing tick.
-- A change from warning to critical belongs to the same episode.
WITH alarm_changes AS (
    SELECT t.*,
           alarm IN ('warning', 'critical') AS elevated,
           lag(alarm) OVER (PARTITION BY code ORDER BY observed_at) AS previous
    FROM tide.timeline AS t
), boundaries AS (
    SELECT *,
           CASE
               WHEN NOT elevated THEN 0
               WHEN previous IN ('warning', 'critical') AND since_previous = cadence THEN 0
               ELSE 1
           END AS starts_here
    FROM alarm_changes
), episodes AS (
    SELECT *,
           sum(starts_here) OVER (
               PARTITION BY code ORDER BY observed_at
               ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW
           ) AS episode
    FROM boundaries
)
SELECT code,
       episode,
       count(*) AS elevated_samples,
       min(observed_at) AS began,
       max(observed_at) AS last_elevated,
       max(height) AS peak,
       bool_or(alarm = 'critical') AS reached_critical,
       array_agg(quality ORDER BY observed_at) AS evidence
FROM episodes
WHERE elevated
GROUP BY code, episode
ORDER BY began, code;

SELECT local_day, code, samples, estimates, outages, elevated,
       peak_measured, mean_height
FROM tide.daily_summary
ORDER BY local_day, code;

SELECT *
FROM tide.gaps(
    from_time => '2026-05-12 20:00:00+00',
    until_time => '2026-05-12 20:31:00+00'
);

-- Enumerate operators' corrections alongside the original sample.
SELECT r.code, r.observed_at, r.height, audit.events
FROM tide.reading AS r
JOIN LATERAL (
    SELECT jsonb_agg(
        jsonb_build_object(
            'at', c.changed_at,
            'from', c.previous_height,
            'to', c.revised_height,
            'operator', c.changed_by
        ) ORDER BY c.id
    ) AS events
    FROM tide.correction AS c
    WHERE (c.code, c.observed_at) = (r.code, r.observed_at)
) AS audit ON audit.events IS NOT NULL
ORDER BY r.observed_at, r.code;
