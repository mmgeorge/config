WITH regional AS (
    SELECT region, SUM(amount) AS amount FROM sales GROUP BY region
)
SELECT region, amount
FROM regional
WHERE amount > (
    WITH totals AS (
        SELECT region, SUM(amount) AS amount FROM returns GROUP BY region
    )
    SELECT AVG(amount) FROM totals
);
