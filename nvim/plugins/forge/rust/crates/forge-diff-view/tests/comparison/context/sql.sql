WITH inactive AS (SELECT id FROM accounts WHERE disabled),
active AS (
  SELECT id, total
  FROM accounts
  WHERE verified
    AND region = 'west'
    AND total >= 75
)
SELECT id FROM active EXCEPT SELECT id FROM inactive;
