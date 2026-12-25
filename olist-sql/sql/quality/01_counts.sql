-- Row counts and nulls in the main columns.
-- Rows: issue_count = difference between the loaded rows and the total published on Kaggle.
-- This also validates the parsing of order_reviews, whose comments contain line breaks.
-- Nulls: issue_count = number of rows where the column is null.

SELECT
    'rows in customers (expected 99441)' AS check_name,
    ABS(COUNT(*) - 99441) AS issue_count
FROM customers
UNION ALL
SELECT
    'rows in orders (expected 99441)' AS check_name,
    ABS(COUNT(*) - 99441) AS issue_count
FROM orders
UNION ALL
SELECT
    'rows in order_items (expected 112650)' AS check_name,
    ABS(COUNT(*) - 112650) AS issue_count
FROM order_items
UNION ALL
SELECT
    'rows in order_payments (expected 103886)' AS check_name,
    ABS(COUNT(*) - 103886) AS issue_count
FROM order_payments
UNION ALL
SELECT
    'rows in order_reviews (expected 99224)' AS check_name,
    ABS(COUNT(*) - 99224) AS issue_count
FROM order_reviews
UNION ALL
SELECT
    'rows in products (expected 32951)' AS check_name,
    ABS(COUNT(*) - 32951) AS issue_count
FROM products
UNION ALL
SELECT
    'rows in sellers (expected 3095)' AS check_name,
    ABS(COUNT(*) - 3095) AS issue_count
FROM sellers
UNION ALL
SELECT
    'rows in geolocation (expected 1000163)' AS check_name,
    ABS(COUNT(*) - 1000163) AS issue_count
FROM geolocation
UNION ALL
SELECT
    'rows in category_translation (expected 71)' AS check_name,
    ABS(COUNT(*) - 71) AS issue_count
FROM category_translation
UNION ALL
SELECT
    'rows in marketing_qualified_leads (expected 8000)' AS check_name,
    ABS(COUNT(*) - 8000) AS issue_count
FROM marketing_qualified_leads
UNION ALL
SELECT
    'rows in closed_deals (expected 842)' AS check_name,
    ABS(COUNT(*) - 842) AS issue_count
FROM closed_deals
UNION ALL
SELECT
    'nulls in customers.customer_unique_id' AS check_name,
    COUNT(*) FILTER (WHERE customer_unique_id IS NULL) AS issue_count
FROM customers
UNION ALL
SELECT
    'nulls in orders.customer_id' AS check_name,
    COUNT(*) FILTER (WHERE customer_id IS NULL) AS issue_count
FROM orders
UNION ALL
SELECT
    'nulls in orders.order_purchase_timestamp' AS check_name,
    COUNT(*) FILTER (WHERE order_purchase_timestamp IS NULL) AS issue_count
FROM orders
UNION ALL
SELECT
    'nulls in orders.order_approved_at' AS check_name,
    COUNT(*) FILTER (WHERE order_approved_at IS NULL) AS issue_count
FROM orders
UNION ALL
SELECT
    'nulls in orders.order_delivered_customer_date' AS check_name,
    COUNT(*) FILTER (WHERE order_delivered_customer_date IS NULL) AS issue_count
FROM orders
UNION ALL
SELECT
    'nulls in order_items.price' AS check_name,
    COUNT(*) FILTER (WHERE price IS NULL) AS issue_count
FROM order_items
UNION ALL
SELECT
    'nulls in order_reviews.review_score' AS check_name,
    COUNT(*) FILTER (WHERE review_score IS NULL) AS issue_count
FROM order_reviews
UNION ALL
SELECT
    'nulls in products.product_category_name' AS check_name,
    COUNT(*) FILTER (WHERE product_category_name IS NULL) AS issue_count
FROM products
UNION ALL
SELECT
    'nulls in marketing_qualified_leads.origin' AS check_name,
    COUNT(*) FILTER (WHERE origin IS NULL) AS issue_count
FROM marketing_qualified_leads
UNION ALL
SELECT
    'nulls in closed_deals.business_segment' AS check_name,
    COUNT(*) FILTER (WHERE business_segment IS NULL) AS issue_count
FROM closed_deals;
