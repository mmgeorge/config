SELECT account_id,
       CASE
         WHEN units >= 80 THEN 'wholesale'
         WHEN units >= 20 THEN 'bulk'
         ELSE 'retail'
       END AS band
FROM monthly_orders;
