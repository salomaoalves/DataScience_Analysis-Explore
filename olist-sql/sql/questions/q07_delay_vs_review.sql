-- Question: How does the average review score change with delivery delay?
-- Level: Intermediate
-- Assumptions: Only 'delivered' orders with a delivery date. Delay = calendar days between
--   the estimated date and delivery (negative = early). One review per order (the latest,
--   in vw_reviews), since some orders have duplicate reviews.
-- Insight: The score collapses when delivery is late. Orders delivered more than 7 days
--   early average 4.32 (63.6% five-star). With a 1-3 day delay the average drops to 3.29,
--   with 4-7 days to 2.10 and with 8-14 days to 1.67, with 70.6% one-star reviews. Since
--   92% of deliveries arrive before the estimated date, late orders are few but hold most
--   of the bad reviews.

-- Delivered orders with the deduplicated review score
WITH orders_with_score AS (
    SELECT
        o.order_id,
        o.delay_days,
        r.review_score
    FROM vw_orders AS o
    INNER JOIN vw_reviews AS r ON o.order_id = r.order_id
    WHERE
        o.order_status = 'delivered'
        AND o.delivered_at IS NOT NULL
),

-- Put each order in a delay bucket (sort_order = position in the chart)
orders_by_bucket AS (
    SELECT
        review_score,
        CASE
            WHEN delay_days < -7 THEN 1
            WHEN delay_days < 0 THEN 2
            WHEN delay_days = 0 THEN 3
            WHEN delay_days <= 3 THEN 4
            WHEN delay_days <= 7 THEN 5
            WHEN delay_days <= 14 THEN 6
            ELSE 7
        END AS sort_order,
        CASE
            WHEN delay_days < -7 THEN 'more than 7 days early'
            WHEN delay_days < 0 THEN '1 to 7 days early'
            WHEN delay_days = 0 THEN 'on the estimated day'
            WHEN delay_days <= 3 THEN '1 to 3 days late'
            WHEN delay_days <= 7 THEN '4 to 7 days late'
            WHEN delay_days <= 14 THEN '8 to 14 days late'
            ELSE 'more than 14 days late'
        END AS delay_bucket
    FROM orders_with_score
)

SELECT
    sort_order,
    delay_bucket,
    COUNT(*) AS orders,
    ROUND(100.0 * COUNT(*) / SUM(COUNT(*)) OVER (), 1) AS orders_pct,
    ROUND(AVG(review_score), 2) AS avg_score,
    ROUND(100.0 * AVG(CASE WHEN review_score = 1 THEN 1 ELSE 0 END), 1) AS score_1_pct,
    ROUND(100.0 * AVG(CASE WHEN review_score = 5 THEN 1 ELSE 0 END), 1) AS score_5_pct
FROM orders_by_bucket
GROUP BY sort_order, delay_bucket
ORDER BY sort_order;
