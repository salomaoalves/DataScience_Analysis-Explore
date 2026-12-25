-- Views shared by the questions. They handle the Olist pitfalls in one place:
-- items and payments aggregated before joining, deduplicated reviews,
-- translated categories, one coordinate per zip prefix and the complete-month period.


-- vw_orders: one row per order, with values already aggregated.
-- Order GMV = items_value (sum of price, freight excluded).
-- delay_days > 0 means delivered after the estimated date.
CREATE OR REPLACE VIEW vw_orders AS
-- Items aggregated per order: GMV, total freight and item count
WITH items_per_order AS (
    SELECT
        order_id,
        COUNT(*) AS item_count,
        SUM(price) AS items_value,
        SUM(freight_value) AS freight_value
    FROM order_items
    GROUP BY order_id
),

-- Payments aggregated per order (an order can have several payments)
payments_per_order AS (
    SELECT
        order_id,
        SUM(payment_value) AS paid_value
    FROM order_payments
    GROUP BY order_id
)

SELECT
    o.order_id,
    o.customer_id,
    c.customer_unique_id,
    c.customer_state,
    c.customer_zip_code_prefix,
    o.order_status,
    o.order_purchase_timestamp AS purchased_at,
    o.order_approved_at AS approved_at,
    o.order_delivered_carrier_date AS shipped_at,
    o.order_estimated_delivery_date AS estimated_delivery_at,
    o.order_delivered_customer_date AS delivered_at,
    i.item_count,
    i.items_value,
    i.freight_value,
    p.paid_value,
    -- Calendar days between the estimated date and delivery (positive = late)
    DATE_DIFF(
        'day',
        CAST(o.order_estimated_delivery_date AS DATE),
        CAST(o.order_delivered_customer_date AS DATE)
    ) AS delay_days,
    -- Delivery time in (fractional) days, from purchase to customer delivery
    DATE_DIFF('minute', o.order_purchase_timestamp, o.order_delivered_customer_date)
    / 1440.0 AS delivery_days
FROM orders AS o
INNER JOIN customers AS c ON o.customer_id = c.customer_id
LEFT JOIN items_per_order AS i ON o.order_id = i.order_id
LEFT JOIN payments_per_order AS p ON o.order_id = p.order_id;


-- vw_geo_zip: a single (average) coordinate per zip code prefix.
-- The geolocation table has many rows per prefix and a few points outside Brazil,
-- which are dropped with a rough bounding box of the country.
CREATE OR REPLACE VIEW vw_geo_zip AS
SELECT
    geolocation_zip_code_prefix AS zip_prefix,
    AVG(geolocation_lat) AS lat,
    AVG(geolocation_lng) AS lng,
    COUNT(*) AS point_count
FROM geolocation
WHERE
    geolocation_lat BETWEEN -34 AND 6
    AND geolocation_lng BETWEEN -74 AND -34
GROUP BY geolocation_zip_code_prefix;


-- vw_reviews: one review per order (the latest), since some orders have several.
CREATE OR REPLACE VIEW vw_reviews AS
SELECT
    order_id,
    review_id,
    review_score,
    review_creation_date,
    review_answer_timestamp
FROM order_reviews
QUALIFY ROW_NUMBER() OVER (
    PARTITION BY order_id
    ORDER BY review_answer_timestamp DESC, review_creation_date DESC, review_id ASC
) = 1;


-- vw_items: one row per item sold, with the category in English.
-- COALESCE covers null categories and categories without a translation.
CREATE OR REPLACE VIEW vw_items AS
SELECT
    oi.order_id,
    oi.order_item_id,
    oi.product_id,
    oi.seller_id,
    oi.price,
    oi.freight_value,
    COALESCE(
        t.product_category_name_english, p.product_category_name, 'unknown'
    ) AS category
FROM order_items AS oi
LEFT JOIN products AS p ON oi.product_id = p.product_id
LEFT JOIN category_translation AS t ON p.product_category_name = t.product_category_name;


-- vw_analysis_period: first and last month with a relevant volume of delivered orders.
-- Rule: months with at least 10% of the median monthly order count. This drops the
-- incomplete ends of the series (start in Sep/2016 and tail in Sep-Oct/2018).
CREATE OR REPLACE VIEW vw_analysis_period AS
-- Delivered orders per purchase month
WITH orders_per_month AS (
    SELECT
        DATE_TRUNC('month', purchased_at) AS purchase_month,
        COUNT(*) AS orders
    FROM vw_orders
    WHERE order_status = 'delivered'
    GROUP BY DATE_TRUNC('month', purchased_at)
),

-- Minimum volume for a month to count as complete
threshold AS (
    SELECT 0.1 * MEDIAN(orders) AS min_orders
    FROM orders_per_month
)

SELECT
    CAST(MIN(m.purchase_month) AS DATE) AS start_month,
    CAST(MAX(m.purchase_month) AS DATE) AS end_month,
    -- Exclusive upper bound, handy for date filters
    CAST(MAX(m.purchase_month) + INTERVAL 1 MONTH AS DATE) AS end_date_exclusive
FROM orders_per_month AS m
CROSS JOIN threshold AS t
WHERE m.orders >= t.min_orders;
