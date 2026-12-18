SELECT meter_id, SUM(watts) AS load_total
FROM samples
WHERE sampled_at >= TIMESTAMP '2026-05-01 00:00:00'
  AND sampled_at <= TIMESTAMP '2026-06-01 00:00:00'
GROUP BY meter_id;
