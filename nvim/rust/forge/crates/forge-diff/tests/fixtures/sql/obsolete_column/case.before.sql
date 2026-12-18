SELECT i.invoice_id,
       i.created_at AS invoice_date,
       i.issued_at AS dispatch_date,
       s.issued_at AS statement_date,
       i.total
FROM invoices AS i
JOIN statements AS s ON s.id = i.statement_id;
