SELECT l.account_id, l.amount
FROM ledger AS l
WHERE l.posted_at > (
  SELECT MAX(l.closed_at)
  FROM periods AS l
  WHERE l.finalized = TRUE
);
