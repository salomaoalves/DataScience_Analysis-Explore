-- Question: What is the monthly GMV and its month-over-month growth?
-- Level: Basic
-- Assumptions: GMV = sum of item price (freight excluded). Only orders with
--   order_status = 'delivered', by purchase month. The series is limited to
--   vw_analysis_period (months with at least 10% of the median monthly order count),
--   which drops the incomplete ends of 2016 and Sep-Oct/2018. Real data: Jan/2017 to
--   Aug/2018.
-- Insight: Monthly GMV grew from R$ 111.8k (Jan/2017) to R$ 838.6k (Aug/2018). The peak was
--   Nov/2017 at R$ 987.8k (+52.4% over October, the Black Friday effect). Jan-Aug/2018
--   added up to R$ 7.22M, 141% above the same period of 2017 (R$ 2.99M). In 2018 growth
--   flattens and monthly GMV moves between R$ 826k and R$ 978k.

-- GMV and orders per purchase month, delivered orders only
WITH monthly_gmv AS (
    SELECT
        CAST(DATE_TRUNC('month', purchased_at) AS DATE) AS purchase_month,
        COUNT(*) AS orders,
        SUM(items_value) AS gmv
    FROM vw_orders
    WHERE order_status = 'delivered'
    GROUP BY DATE_TRUNC('month', purchased_at)
),

-- Keep complete months only
monthly_gmv_in_period AS (
    SELECT g.*
    FROM monthly_gmv AS g
    CROSS JOIN vw_analysis_period AS p
    WHERE g.purchase_month BETWEEN p.start_month AND p.end_month
)

SELECT
    purchase_month,
    orders,
    ROUND(gmv, 2) AS gmv,
    ROUND(gmv / orders, 2) AS avg_ticket,
    -- Change versus the previous month (null for the first month of the series)
    ROUND(100.0 * (gmv / LAG(gmv) OVER (ORDER BY purchase_month) - 1), 2) AS growth_pct
FROM monthly_gmv_in_period
ORDER BY purchase_month;
