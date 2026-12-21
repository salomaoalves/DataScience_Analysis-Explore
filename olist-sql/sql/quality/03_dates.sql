-- Consistency of the order lifecycle dates.
-- Each row counts the orders (or reviews) that break the expected order of events.

SELECT
    'customer delivery before purchase' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE order_delivered_customer_date < order_purchase_timestamp
UNION ALL
SELECT
    'approval before purchase' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE order_approved_at < order_purchase_timestamp
UNION ALL
SELECT
    'carrier handoff before purchase' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE order_delivered_carrier_date < order_purchase_timestamp
UNION ALL
SELECT
    'customer delivery before carrier handoff' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE order_delivered_customer_date < order_delivered_carrier_date
UNION ALL
SELECT
    'delivered orders without delivery date' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE
    order_status = 'delivered'
    AND order_delivered_customer_date IS NULL
UNION ALL
SELECT
    'non-delivered orders with delivery date' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE
    order_status <> 'delivered'
    AND order_delivered_customer_date IS NOT NULL
UNION ALL
SELECT
    'estimated delivery before purchase' AS check_name,
    COUNT(*) AS issue_count
FROM orders
WHERE order_estimated_delivery_date < order_purchase_timestamp
UNION ALL
SELECT
    'review answered before it was created' AS check_name,
    COUNT(*) AS issue_count
FROM order_reviews
WHERE review_answer_timestamp < review_creation_date
UNION ALL
SELECT
    'deal won before the MQL first contact' AS check_name,
    COUNT(*) AS issue_count
FROM closed_deals AS d
INNER JOIN marketing_qualified_leads AS m ON d.mql_id = m.mql_id
WHERE CAST(d.won_date AS DATE) < m.first_contact_date;
