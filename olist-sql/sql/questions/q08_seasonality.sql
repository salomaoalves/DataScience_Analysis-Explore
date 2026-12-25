-- Question: How are sales distributed by weekday and hour, and what was the effect of
--   Black Friday 2017?
-- Level: Intermediate
-- Assumptions: 'delivered' orders, by purchase date/time (dataset time zone). The
--   distribution covers the whole history, with hours grouped into 4 periods.
--   Black Friday 2017 = 2017-11-24. "BF week" = 2017-11-20 to 2017-11-26 (Monday to
--   Sunday). The bf_* columns compare, for each weekday, the orders of the BF week with
--   the average of the same weekday in the rest of November 2017.
-- Insight: Purchases concentrate early in the week (Monday has 16.3% of orders, Saturday
--   only 10.9%) and in the afternoon (12h-17h, 38.5% of orders). In the Black Friday 2017
--   week, Friday (Nov 24) had 1,147 orders, 7.14 times the average of the other November
--   Fridays. Saturday and Sunday were 3.66 and 2.47 times above. Monday to Wednesday of
--   that week were below average (0.85 to 0.99 times): customers waited for Friday.

-- Delivered orders with ISO weekday (1 = Monday) and purchase hour
WITH orders AS (
    SELECT
        purchased_at,
        ISODOW(purchased_at) AS weekday_num,
        HOUR(purchased_at) AS purchase_hour
    FROM vw_orders
    WHERE order_status = 'delivered'
),

-- Distribution of the whole history by weekday and period of the day
distribution AS (
    SELECT
        weekday_num,
        COUNT(*) FILTER (WHERE purchase_hour BETWEEN 0 AND 5) AS night_0h_5h,
        COUNT(*) FILTER (WHERE purchase_hour BETWEEN 6 AND 11) AS morning_6h_11h,
        COUNT(*) FILTER (WHERE purchase_hour BETWEEN 12 AND 17) AS afternoon_12h_17h,
        COUNT(*) FILTER (WHERE purchase_hour BETWEEN 18 AND 23) AS evening_18h_23h,
        COUNT(*) AS total_orders
    FROM orders
    GROUP BY weekday_num
),

-- Orders per day in November 2017, flagging the Black Friday week
november_2017 AS (
    SELECT
        CAST(purchased_at AS DATE) AS purchase_day,
        ANY_VALUE(weekday_num) AS weekday_num,
        CAST(purchased_at AS DATE) BETWEEN DATE '2017-11-20' AND DATE '2017-11-26'
            AS is_bf_week,
        COUNT(*) AS orders
    FROM orders
    WHERE purchased_at >= DATE '2017-11-01' AND purchased_at < DATE '2017-12-01'
    GROUP BY CAST(purchased_at AS DATE)
),

-- For each weekday: orders in the BF week versus the average of the rest of the month
bf_comparison AS (
    SELECT
        weekday_num,
        SUM(orders) FILTER (WHERE is_bf_week) AS bf_week_orders,
        AVG(orders) FILTER (WHERE NOT is_bf_week) AS bf_other_weeks_avg
    FROM november_2017
    GROUP BY weekday_num
)

SELECT
    d.weekday_num,
    ['Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday', 'Sunday'][d.weekday_num]
        AS weekday_name,
    d.night_0h_5h,
    d.morning_6h_11h,
    d.afternoon_12h_17h,
    d.evening_18h_23h,
    d.total_orders,
    ROUND(100.0 * d.total_orders / SUM(d.total_orders) OVER (), 1) AS total_pct,
    b.bf_week_orders,
    ROUND(b.bf_other_weeks_avg, 1) AS bf_other_weeks_avg,
    -- How many times the BF week sold compared with a regular November day
    ROUND(b.bf_week_orders / b.bf_other_weeks_avg, 2) AS bf_multiplier
FROM distribution AS d
LEFT JOIN bf_comparison AS b ON d.weekday_num = b.weekday_num
ORDER BY d.weekday_num;
