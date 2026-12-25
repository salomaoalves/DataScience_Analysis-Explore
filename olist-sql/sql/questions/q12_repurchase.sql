-- Question: What is the repurchase rate and the average time until the next order?
-- Level: Advanced
-- Assumptions: Customer = customer_unique_id. Only 'delivered' orders. Repurchase rate =
--   customers with 2+ orders / all customers. The interval is measured between
--   consecutive orders of the same customer (LEAD). Same-day orders are reported apart,
--   since they are usually one cart split in two, not a real repurchase.
-- Insight: Only 3.0% of customers (2,801 of 93,358) placed more than one delivered order.
--   Of the 3,120 intervals between orders, 922 are on the same day (split cart). Excluding
--   those, the next order comes after 112.3 days on average (median 71.4).

-- Delivered orders with the date of the same customer's next order
WITH customer_orders AS (
    SELECT
        customer_unique_id,
        purchased_at,
        LEAD(purchased_at) OVER (
            PARTITION BY customer_unique_id ORDER BY purchased_at
        ) AS next_purchased_at
    FROM vw_orders
    WHERE order_status = 'delivered'
),

-- Intervals (in days) between an order and the next one
intervals AS (
    SELECT DATE_DIFF('minute', purchased_at, next_purchased_at) / 1440.0 AS days_to_next
    FROM customer_orders
    WHERE next_purchased_at IS NOT NULL
),

-- Number of orders per customer
orders_per_customer AS (
    SELECT
        customer_unique_id,
        COUNT(*) AS orders
    FROM customer_orders
    GROUP BY customer_unique_id
),

-- Customer and repurchase summary
customer_summary AS (
    SELECT
        COUNT(*) AS customers,
        COUNT(*) FILTER (WHERE orders >= 2) AS repeat_customers,
        SUM(orders) AS orders
    FROM orders_per_customer
),

-- Interval summary, keeping same-day orders apart
interval_summary AS (
    SELECT
        COUNT(*) AS intervals,
        COUNT(*) FILTER (WHERE days_to_next < 1) AS same_day_intervals,
        AVG(days_to_next) FILTER (WHERE days_to_next >= 1) AS avg_days,
        MEDIAN(days_to_next) FILTER (WHERE days_to_next >= 1) AS median_days
    FROM intervals
)

SELECT
    c.customers,
    c.orders,
    c.repeat_customers,
    ROUND(100.0 * c.repeat_customers / c.customers, 2) AS repurchase_rate_pct,
    i.intervals,
    i.same_day_intervals,
    ROUND(i.avg_days, 1) AS avg_days_to_next_order,
    ROUND(i.median_days, 1) AS median_days_to_next_order
FROM customer_summary AS c
CROSS JOIN interval_summary AS i;
