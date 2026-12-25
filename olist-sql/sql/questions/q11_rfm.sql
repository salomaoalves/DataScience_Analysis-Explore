-- Question: How do customers split into RFM segments, and how much revenue does each
--   segment represent?
-- Level: Advanced
-- Assumptions: Customer = customer_unique_id. Only 'delivered' orders. Reference date =
--   day after the last purchase in the dataset. R = days since the last purchase,
--   F = number of orders, M = GMV (sum of price, freight excluded). Scores from 1 to 5 with
--   NTILE (5 = best). Since most customers have a single order, the F NTILE breaks ties by
--   amount spent: in practice F means "frequency, then value". Segments use R and
--   FM = rounded average of F and M (1 to 5).
-- Insight: Three segments hold the value: Champions (16.8% of customers, 31.7% of
--   revenue), At risk (15.8% and 30.7%) and Loyal (8.1% and 14.3%). Together they are
--   40.7% of customers and 76.7% of revenue. At risk customers spend R$ 275.40 on average
--   but have not bought for about 394 days: they are the main reactivation target. Average
--   frequency is at most 1.09 in every segment, so here RFM separates customers by recency
--   and value.

-- Reference date used to compute recency
WITH reference AS (
    SELECT CAST(MAX(purchased_at) AS DATE) + 1 AS reference_date
    FROM vw_orders
    WHERE order_status = 'delivered'
),

-- Raw recency, frequency and monetary metrics per customer
customer_metrics AS (
    SELECT
        o.customer_unique_id,
        DATE_DIFF('day', CAST(MAX(o.purchased_at) AS DATE), MAX(r.reference_date))
            AS recency_days,
        COUNT(*) AS frequency,
        SUM(o.items_value) AS monetary
    FROM vw_orders AS o
    CROSS JOIN reference AS r
    WHERE
        o.order_status = 'delivered'
        AND o.items_value IS NOT NULL
    GROUP BY o.customer_unique_id
),

-- Scores from 1 to 5 (5 = most recent, most frequent, highest value).
-- customer_unique_id breaks ties, so the result does not change between runs.
scores AS (
    SELECT
        *,
        NTILE(5) OVER (ORDER BY recency_days DESC, customer_unique_id ASC) AS r_score,
        NTILE(5) OVER (
            ORDER BY frequency ASC, monetary ASC, customer_unique_id ASC
        ) AS f_score,
        NTILE(5) OVER (ORDER BY monetary ASC, customer_unique_id ASC) AS m_score
    FROM customer_metrics
),

-- Combined frequency and value score
scores_fm AS (
    SELECT
        *,
        CAST(ROUND((f_score + m_score) / 2.0) AS INTEGER) AS fm_score
    FROM scores
),

-- Named segments. The CASE order matters: the first matching rule wins.
segments AS (
    SELECT
        *,
        CASE
            -- Bought recently and are at the top of frequency and value
            WHEN r_score >= 4 AND fm_score >= 4 THEN 'Champions'
            -- High frequency and value, medium recency
            WHEN r_score = 3 AND fm_score >= 4 THEN 'Loyal'
            -- Used to be good customers but have not bought for a long time
            WHEN r_score <= 2 AND fm_score >= 4 THEN 'At risk'
            -- Bought recently, with medium frequency and value
            WHEN r_score >= 4 AND fm_score = 3 THEN 'Potential loyalists'
            -- Bought recently, with low frequency and value
            WHEN r_score >= 4 AND fm_score <= 2 THEN 'New customers'
            -- Medium recency and medium or low frequency and value
            WHEN r_score = 3 AND fm_score <= 3 THEN 'Need attention'
            -- Old customers with medium frequency and value
            WHEN r_score <= 2 AND fm_score = 3 THEN 'About to sleep'
            -- Old customers with low frequency and value (r_score <= 2 and fm_score <= 2)
            ELSE 'Hibernating'
        END AS segment
    FROM scores_fm
)

SELECT
    segment,
    COUNT(*) AS customers,
    ROUND(100.0 * COUNT(*) / SUM(COUNT(*)) OVER (), 1) AS customers_pct,
    ROUND(SUM(monetary), 2) AS revenue,
    ROUND(100.0 * SUM(monetary) / SUM(SUM(monetary)) OVER (), 1) AS revenue_pct,
    ROUND(AVG(recency_days), 0) AS avg_recency_days,
    ROUND(AVG(frequency), 2) AS avg_frequency,
    ROUND(AVG(monetary), 2) AS avg_spend
FROM segments
GROUP BY segment
ORDER BY revenue DESC;
