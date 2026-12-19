SELECT name FROM stores ORDER BY name LIMIT 10;

SELECT seller_id, COUNT(*)
FROM sales
GROUP BY seller_id
HAVING COUNT(*) > ;
