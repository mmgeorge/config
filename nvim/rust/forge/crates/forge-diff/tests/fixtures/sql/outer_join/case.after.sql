SELECT c.code, COUNT(p.id) AS published
FROM categories AS c
LEFT JOIN posts AS p
  ON p.category_id = c.id
 AND p.published = TRUE
GROUP BY c.code;
