-- Question: What are the 50th, 90th and 95th percentiles of delivery time by state?
-- Level: Intermediate
-- Assumptions: Only 'delivered' orders with a delivery date. Delivery time = (fractional)
--   days between purchase and customer delivery. Percentiles with quantile_cont. The 'BR'
--   row is the country total (GROUPING SETS).
-- Insight: In Brazil, half of the orders arrive within 10.2 days and 95% within 29.3 days.
--   The regional gap is large: the p50 is 7.2 days in SP versus 25.9 in AM, and RR has a
--   p95 of 71.2 days. Slow does not mean late: AM has only 2.8% late orders (the promised
--   date is generous), while AL leads late deliveries with 21.4%.

-- Delivered orders with the delivery time
WITH deliveries AS (
    SELECT
        customer_state AS state,
        delivery_days,
        delay_days
    FROM vw_orders
    WHERE
        order_status = 'delivered'
        AND delivered_at IS NOT NULL
        AND delivery_days >= 0
)

SELECT
    COALESCE(state, 'BR') AS state,
    COUNT(*) AS orders,
    ROUND(QUANTILE_CONT(delivery_days, 0.50), 1) AS p50_days,
    ROUND(QUANTILE_CONT(delivery_days, 0.90), 1) AS p90_days,
    ROUND(QUANTILE_CONT(delivery_days, 0.95), 1) AS p95_days,
    -- Share of orders delivered after the estimated date
    ROUND(100.0 * AVG(CASE WHEN delay_days > 0 THEN 1 ELSE 0 END), 1) AS late_pct
FROM deliveries
GROUP BY GROUPING SETS ((state), ())
ORDER BY GROUPING(state), p50_days DESC, state ASC;
