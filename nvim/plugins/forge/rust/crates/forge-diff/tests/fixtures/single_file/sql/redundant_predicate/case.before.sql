SELECT p.sku
FROM products AS p
WHERE EXISTS (
  SELECT 1 FROM stock AS s
  WHERE s.sku = p.sku
    AND s.available > 0
    AND s.available > 0
);
