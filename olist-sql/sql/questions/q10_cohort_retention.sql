-- Question: What is the monthly retention by first-purchase cohort?
-- Level: Advanced
-- Assumptions: Customer = customer_unique_id (customer_id changes on every order). Only
--   'delivered' orders inside vw_analysis_period. Cohort = month of the first purchase in
--   the period. retention_pct = active customers in month N / cohort size (month 0 = 100%).
--   Long format output (cohort, months_since_first), ready for a heatmap.
-- Insight: Retention is very low, which is a trait of the business, not an error. On
--   average only 0.48% of each cohort buys again in the month after the first purchase
--   (between 0.18% and 0.72% depending on the cohort), and no cohort goes above 0.72% in
--   any month. Olist works as an acquisition channel, not a recurring one.

-- Delivered orders in the period, with the purchase month
WITH order_months AS (
    SELECT DISTINCT
        o.customer_unique_id,
        CAST(DATE_TRUNC('month', o.purchased_at) AS DATE) AS purchase_month
    FROM vw_orders AS o
    CROSS JOIN vw_analysis_period AS p
    WHERE
        o.order_status = 'delivered'
        AND o.purchased_at >= p.start_month
        AND o.purchased_at < p.end_date_exclusive
),

-- Month of each customer's first purchase (the cohort)
first_purchase AS (
    SELECT
        customer_unique_id,
        MIN(purchase_month) AS cohort
    FROM order_months
    GROUP BY customer_unique_id
),

-- Active customers per cohort and distance (in months) from the first purchase
activity AS (
    SELECT
        f.cohort,
        DATE_DIFF('month', f.cohort, m.purchase_month) AS months_since_first,
        COUNT(DISTINCT m.customer_unique_id) AS customers
    FROM order_months AS m
    INNER JOIN first_purchase AS f ON m.customer_unique_id = f.customer_unique_id
    GROUP BY f.cohort, DATE_DIFF('month', f.cohort, m.purchase_month)
)

SELECT
    cohort,
    months_since_first,
    customers,
    -- Cohort size = customers in month 0
    ROUND(
        100.0 * customers
        / FIRST_VALUE(customers) OVER (PARTITION BY cohort ORDER BY months_since_first),
        2
    ) AS retention_pct
FROM activity
ORDER BY cohort, months_since_first;
