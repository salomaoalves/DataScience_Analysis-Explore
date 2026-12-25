-- Key integrity across tables.
-- Each row counts the records that break the rule described in check_name.

-- order_id must be unique in orders
SELECT
    'duplicate order_id in orders' AS check_name,
    COUNT(*) - COUNT(DISTINCT order_id) AS issue_count
FROM orders
UNION ALL
-- Items pointing to an order that does not exist
SELECT
    'items without an order' AS check_name,
    COUNT(*) AS issue_count
FROM order_items AS oi
ANTI JOIN orders AS o ON oi.order_id = o.order_id
UNION ALL
-- Orders without any item (usually canceled or unavailable)
SELECT
    'orders without items' AS check_name,
    COUNT(*) AS issue_count
FROM orders AS o
ANTI JOIN order_items AS oi ON o.order_id = oi.order_id
UNION ALL
-- Payments pointing to an order that does not exist
SELECT
    'payments without an order' AS check_name,
    COUNT(*) AS issue_count
FROM order_payments AS op
ANTI JOIN orders AS o ON op.order_id = o.order_id
UNION ALL
-- Orders that received more than one review
SELECT
    'orders with duplicate reviews' AS check_name,
    COUNT(*) AS issue_count
FROM (
    SELECT order_id
    FROM order_reviews
    GROUP BY order_id
    HAVING COUNT(*) > 1
) AS dup
UNION ALL
-- Repeated review_id (the same review attached to different orders)
SELECT
    'duplicate review_id in order_reviews' AS check_name,
    COUNT(*) - COUNT(DISTINCT review_id) AS issue_count
FROM order_reviews
UNION ALL
-- Items with an unknown product or seller
SELECT
    'items with product_id not in products' AS check_name,
    COUNT(*) AS issue_count
FROM order_items AS oi
ANTI JOIN products AS p ON oi.product_id = p.product_id
UNION ALL
SELECT
    'items with seller_id not in sellers' AS check_name,
    COUNT(*) AS issue_count
FROM order_items AS oi
ANTI JOIN sellers AS s ON oi.seller_id = s.seller_id
UNION ALL
-- Product categories missing from the translation table
SELECT
    'categories without translation' AS check_name,
    COUNT(DISTINCT p.product_category_name) AS issue_count
FROM products AS p
ANTI JOIN category_translation AS t ON p.product_category_name = t.product_category_name
WHERE p.product_category_name IS NOT NULL
UNION ALL
-- Zip code prefixes without a coordinate in geolocation
SELECT
    'customer zip prefixes without geolocation' AS check_name,
    COUNT(DISTINCT c.customer_zip_code_prefix) AS issue_count
FROM customers AS c
ANTI JOIN geolocation AS g ON c.customer_zip_code_prefix = g.geolocation_zip_code_prefix
UNION ALL
SELECT
    'seller zip prefixes without geolocation' AS check_name,
    COUNT(DISTINCT s.seller_zip_code_prefix) AS issue_count
FROM sellers AS s
ANTI JOIN geolocation AS g ON s.seller_zip_code_prefix = g.geolocation_zip_code_prefix
UNION ALL
-- Closed deals whose MQL is not in the leads table
SELECT
    'closed_deals without a matching MQL' AS check_name,
    COUNT(*) AS issue_count
FROM closed_deals AS cd
ANTI JOIN marketing_qualified_leads AS m ON cd.mql_id = m.mql_id
UNION ALL
-- Funnel sellers that do not appear in the e-commerce sellers table
SELECT
    'closed_deals with seller_id not in sellers' AS check_name,
    COUNT(*) AS issue_count
FROM closed_deals AS cd
ANTI JOIN sellers AS s ON cd.seller_id = s.seller_id;
