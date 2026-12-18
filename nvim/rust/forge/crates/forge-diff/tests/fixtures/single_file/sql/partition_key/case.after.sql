WITH readings(station, day, minute, height) AS (
    VALUES ('BAY', 1, 10, 2.1::numeric), ('HBR', 1, 10, 1.8::numeric)
)
SELECT station, lag(height) OVER series AS prior
FROM readings
WINDOW series AS (PARTITION BY station, day ORDER BY minute);
