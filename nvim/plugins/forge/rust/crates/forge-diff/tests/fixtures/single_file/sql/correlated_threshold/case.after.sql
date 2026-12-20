SELECT current_reading.sensor_id, current_reading.value
FROM readings AS current_reading
WHERE current_reading.value > (
    SELECT AVG(history.value)
    FROM readings AS history
    WHERE history.sensor_id = current_reading.sensor_id
      AND history.quality = 'verified'
);
