-- Question: What is the 7-day moving average of daily GMV?
-- Level: Intermediate
-- Assumptions: GMV = sum of item price (freight excluded), only 'delivered' orders, by
--   purchase day. Period from vw_analysis_period (complete months only: Jan/2017 to
--   Aug/2018 in the real data). Days without sales count as GMV 0 (full calendar). The
--   moving average starts on the 7th day.
-- Insight: Black Friday (2017-11-24) is the biggest day in the series: 1,147 orders and
--   R$ 149.9k of GMV, 2.5 times the second biggest day (2017-11-25, R$ 59.9k). The 7-day
--   moving average peaks on 2017-11-29 (R$ 61.6k). Outside that event, the strongest days
--   are around R$ 55k (e.g. 2018-05-16). The last days of Aug/2018 have few orders because
--   the dataset ends there.

-- Calendar with every day of the analysis period
WITH calendar AS (
    SELECT
        CAST(
            UNNEST(
                GENERATE_SERIES(
                    CAST(start_month AS TIMESTAMP),
                    CAST(end_date_exclusive AS TIMESTAMP) - INTERVAL 1 DAY,
                    INTERVAL 1 DAY
                )
            ) AS DATE
        ) AS purchase_day
    FROM vw_analysis_period
),

-- GMV and orders per purchase day
daily_gmv AS (
    SELECT
        CAST(purchased_at AS DATE) AS purchase_day,
        COUNT(*) AS orders,
        SUM(items_value) AS gmv
    FROM vw_orders
    WHERE order_status = 'delivered'
    GROUP BY CAST(purchased_at AS DATE)
),

-- Join the calendar with sales, filling empty days with zero
daily_series AS (
    SELECT
        c.purchase_day,
        COALESCE(g.orders, 0) AS orders,
        COALESCE(g.gmv, 0) AS gmv
    FROM calendar AS c
    LEFT JOIN daily_gmv AS g ON c.purchase_day = g.purchase_day
)

SELECT
    purchase_day,
    orders,
    ROUND(gmv, 2) AS gmv,
    -- Average of the last 7 days, including the current one
    CASE
        WHEN ROW_NUMBER() OVER (ORDER BY purchase_day) >= 7
            THEN ROUND(
                AVG(gmv) OVER (ORDER BY purchase_day ROWS BETWEEN 6 PRECEDING AND CURRENT ROW),
                2
            )
    END AS gmv_7d_moving_avg
FROM daily_series
ORDER BY purchase_day;
