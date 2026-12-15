-- Input: raw_transactions and dataset_bounds, created by run.py.
-- Invoice/line quantities and prices must match exactly for a reversal.
CREATE TABLE valid_sale_lines AS
SELECT * FROM raw_transactions
WHERE invoice_no <> '' AND UPPER(SUBSTR(invoice_no, 1, 1)) <> 'C'
  AND stock_code <> '' AND quantity > 0 AND unit_price > 0
  AND invoice_date <> '' AND country <> '';

CREATE TABLE sale_orders_before_reversals AS
SELECT invoice_no, MIN(invoice_date) AS invoice_date,
       MIN(invoice_minute) AS invoice_minute, MIN(invoice_month) AS invoice_month,
       MIN(customer_id) AS customer_id, MIN(country) AS country,
       SUM(quantity) AS units, ROUND(SUM(quantity * unit_price), 4) AS revenue
FROM valid_sale_lines
GROUP BY invoice_no;

CREATE TABLE sale_items AS
SELECT invoice_no, stock_code, unit_price, SUM(quantity) AS quantity
FROM valid_sale_lines GROUP BY invoice_no, stock_code, unit_price;
CREATE INDEX sale_items_invoice ON sale_items (invoice_no);

-- Only complete negative cancellation invoices with a known customer can match.
CREATE TABLE return_orders AS
SELECT invoice_no, MIN(invoice_minute) AS invoice_minute,
       MIN(customer_id) AS customer_id, MIN(country) AS country,
       -SUM(quantity) AS units, ROUND(-SUM(quantity * unit_price), 4) AS revenue
FROM raw_transactions
WHERE UPPER(SUBSTR(invoice_no, 1, 1)) = 'C'
GROUP BY invoice_no
HAVING MIN(customer_id) <> '' AND MIN(customer_id) = MAX(customer_id)
   AND MIN(country) <> '' AND MIN(country) = MAX(country)
   AND SUM(CASE WHEN quantity >= 0 OR unit_price <= 0 OR stock_code = ''
                THEN 1 ELSE 0 END) = 0;

CREATE TABLE return_items AS
SELECT r.invoice_no, r.stock_code, r.unit_price, -SUM(r.quantity) AS quantity
FROM raw_transactions r JOIN return_orders o ON r.invoice_no = o.invoice_no
GROUP BY r.invoice_no, r.stock_code, r.unit_price;
CREATE INDEX return_items_invoice ON return_items (invoice_no);

CREATE TABLE reversal_candidates AS
SELECT s.invoice_no AS sale_invoice, r.invoice_no AS return_invoice
FROM sale_orders_before_reversals s
JOIN return_orders r ON s.customer_id = r.customer_id AND s.customer_id <> ''
  AND s.country = r.country AND s.units = r.units AND s.revenue = r.revenue
  AND r.invoice_minute >= s.invoice_minute
  AND r.invoice_minute <= s.invoice_minute + 1440
WHERE NOT EXISTS (
    SELECT 1 FROM sale_items si
    WHERE si.invoice_no = s.invoice_no AND NOT EXISTS (
        SELECT 1 FROM return_items ri
        WHERE ri.invoice_no = r.invoice_no AND ri.stock_code = si.stock_code
          AND ri.unit_price = si.unit_price AND ri.quantity = si.quantity
    )
)
AND NOT EXISTS (
    SELECT 1 FROM return_items ri
    WHERE ri.invoice_no = r.invoice_no AND NOT EXISTS (
        SELECT 1 FROM sale_items si
        WHERE si.invoice_no = s.invoice_no AND si.stock_code = ri.stock_code
          AND si.unit_price = ri.unit_price AND si.quantity = ri.quantity
    )
);

-- Ambiguous matches are left in gross sales, not guessed away.
CREATE TABLE matched_reversals AS
SELECT sale_invoice, return_invoice FROM (
    SELECT *, COUNT(*) OVER (PARTITION BY sale_invoice) AS sale_matches,
           COUNT(*) OVER (PARTITION BY return_invoice) AS return_matches
    FROM reversal_candidates
) c WHERE sale_matches = 1 AND return_matches = 1;

CREATE TABLE sales AS
SELECT s.* FROM valid_sale_lines s
WHERE NOT EXISTS (
    SELECT 1 FROM matched_reversals m WHERE m.sale_invoice = s.invoice_no
);

CREATE TABLE orders AS
SELECT invoice_no, MIN(invoice_date) AS invoice_date,
       MIN(invoice_minute) AS invoice_minute, MIN(invoice_month) AS invoice_month,
       MIN(customer_id) AS customer_id, MIN(country) AS country,
       SUM(quantity) AS units, ROUND(SUM(quantity * unit_price), 4) AS revenue
FROM sales GROUP BY invoice_no;

CREATE VIEW monthly_revenue AS
SELECT invoice_month AS month, COUNT(*) AS orders,
       ROUND(SUM(revenue), 2) AS revenue_gbp
FROM orders, dataset_bounds b
WHERE invoice_month >= b.first_full_month AND invoice_month <= b.last_full_month
GROUP BY invoice_month;

CREATE VIEW customer_orders AS
SELECT * FROM orders WHERE customer_id <> '';

CREATE VIEW customer_cohort_orders AS
SELECT *, MIN(invoice_month) OVER (PARTITION BY customer_id) AS cohort_month,
       ROW_NUMBER() OVER (PARTITION BY customer_id
                          ORDER BY invoice_minute, invoice_no) AS order_number
FROM customer_orders;

-- Later means a later calendar month, not just another order in month zero.
CREATE VIEW cohort_retention AS
SELECT cohort_month, COUNT(DISTINCT customer_id) AS customers,
       COUNT(DISTINCT CASE WHEN invoice_month > cohort_month THEN customer_id END)
           AS returned_later,
       ROUND(100.0 * COUNT(DISTINCT CASE WHEN invoice_month > cohort_month
                                         THEN customer_id END)
             / COUNT(DISTINCT customer_id), 1) AS returned_later_pct
FROM customer_cohort_orders
GROUP BY cohort_month;

-- Share of each cohort with an order N calendar months after its first month.
-- Only full months are counted, so the partial final month never shows a drop.
CREATE VIEW cohort_retention_matrix AS
WITH RECURSIVE activity AS (
    SELECT DISTINCT o.customer_id, o.cohort_month,
           (CAST(SUBSTR(o.invoice_month, 1, 4) AS INTEGER) * 12
              + CAST(SUBSTR(o.invoice_month, 6, 2) AS INTEGER))
         - (CAST(SUBSTR(o.cohort_month, 1, 4) AS INTEGER) * 12
              + CAST(SUBSTR(o.cohort_month, 6, 2) AS INTEGER)) AS months_since_first
    FROM customer_cohort_orders o, dataset_bounds b
    WHERE o.invoice_month <= b.last_full_month
), sizes AS (
    SELECT cohort_month, COUNT(*) AS customers
    FROM activity WHERE months_since_first = 0 GROUP BY cohort_month
), observable AS (
    SELECT s.cohort_month, s.customers, 0 AS months_since_first,
           (CAST(SUBSTR(b.last_full_month, 1, 4) AS INTEGER) * 12
              + CAST(SUBSTR(b.last_full_month, 6, 2) AS INTEGER))
         - (CAST(SUBSTR(s.cohort_month, 1, 4) AS INTEGER) * 12
              + CAST(SUBSTR(s.cohort_month, 6, 2) AS INTEGER)) AS last_offset
    FROM sizes s CROSS JOIN dataset_bounds b
    UNION ALL
    SELECT cohort_month, customers, months_since_first + 1, last_offset
    FROM observable WHERE months_since_first < last_offset
)
SELECT m.cohort_month, m.months_since_first, m.customers,
       COUNT(a.customer_id) AS active_customers,
       ROUND(100.0 * COUNT(a.customer_id) / m.customers, 1) AS retention_pct
FROM observable m LEFT JOIN activity a
    ON a.cohort_month = m.cohort_month
   AND a.months_since_first = m.months_since_first
GROUP BY m.cohort_month, m.months_since_first, m.customers;

CREATE VIEW customer_rfm AS
SELECT customer_id, COUNT(*) AS frequency, ROUND(SUM(revenue), 2) AS monetary_gbp,
       CAST(FLOOR((MAX(b.last_minute) - MAX(invoice_minute)) / 1440.0) AS INTEGER)
           AS recency_days
FROM customer_orders CROSS JOIN dataset_bounds b
GROUP BY customer_id;

-- Transparent, fixed business rules; not inferred clusters.
CREATE VIEW customer_segments AS
SELECT *,
       CASE
         WHEN recency_days <= 90 AND frequency >= 3 AND monetary_gbp >= 1000
           THEN 'High-value repeat'
         WHEN recency_days <= 90 AND frequency >= 2 THEN 'Active repeat'
         WHEN recency_days > 90 AND frequency >= 2 THEN 'At-risk repeat'
         WHEN recency_days <= 90 THEN 'Recent one-order'
         ELSE 'Inactive one-order'
       END AS segment
FROM customer_rfm;

CREATE VIEW segment_summary AS
SELECT segment, COUNT(*) AS customers, ROUND(SUM(monetary_gbp), 2) AS revenue_gbp,
       ROUND(AVG(monetary_gbp), 2) AS revenue_per_customer_gbp
FROM customer_segments GROUP BY segment;

-- Merchandise codes begin with five digits. Other positive lines (e.g.
-- postage) remain in sales totals, not product rankings.
CREATE VIEW product_lines AS
SELECT * FROM sales
WHERE LENGTH(stock_code) BETWEEN 5 AND 8
  AND SUBSTR(stock_code, 1, 1) BETWEEN '0' AND '9'
  AND SUBSTR(stock_code, 2, 1) BETWEEN '0' AND '9'
  AND SUBSTR(stock_code, 3, 1) BETWEEN '0' AND '9'
  AND SUBSTR(stock_code, 4, 1) BETWEEN '0' AND '9'
  AND SUBSTR(stock_code, 5, 1) BETWEEN '0' AND '9';

CREATE VIEW products AS
SELECT stock_code, MIN(description) AS example_description,
       COUNT(DISTINCT invoice_no) AS orders, SUM(quantity) AS units,
       ROUND(SUM(quantity * unit_price), 2) AS revenue_gbp
FROM product_lines GROUP BY stock_code;

CREATE VIEW product_order_events AS
SELECT p.stock_code, o.customer_id, o.invoice_no, o.invoice_minute,
       ROUND(SUM(p.quantity * p.unit_price), 4) AS revenue
FROM product_lines p JOIN customer_orders o ON p.invoice_no = o.invoice_no
GROUP BY p.stock_code, o.customer_id, o.invoice_no, o.invoice_minute;

CREATE VIEW product_reorders AS
SELECT stock_code, COUNT(*) AS reorder_orders,
       COUNT(DISTINCT customer_id) AS reorder_customers,
       ROUND(SUM(revenue), 2) AS reorder_revenue_gbp
FROM (
    SELECT *, ROW_NUMBER() OVER (
        PARTITION BY customer_id, stock_code ORDER BY invoice_minute, invoice_no
    ) AS purchase_number
    FROM product_order_events
) events
WHERE purchase_number > 1
GROUP BY stock_code;

CREATE VIEW country_revenue AS
SELECT country, COUNT(*) AS orders, ROUND(SUM(revenue), 2) AS revenue_gbp
FROM orders GROUP BY country HAVING COUNT(*) >= 20;
