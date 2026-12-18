SELECT account_id,
       CASE
         WHEN units >= 20 THEN 'bulk'
         WHEN units >= 80 THEN 'wholesale'
         ELSE 'retail'
       END AS band
FROM monthly_orders;
