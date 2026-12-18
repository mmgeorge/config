SELECT entry.account_id, entry.amount
FROM ledger AS entry
WHERE entry.posted_at > (
  SELECT MAX(l.closed_at)
  FROM periods AS l
  WHERE l.finalized = TRUE
);
