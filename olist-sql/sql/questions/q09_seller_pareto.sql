-- Question: What % of sellers concentrates 80% of revenue?
-- Level: Advanced
-- Assumptions: Revenue = GMV = sum of item price (freight excluded), only 'delivered'
--   orders. Only sellers with at least one delivered sale. Output: Pareto curve by seller
--   percentile (1% to 100%), from largest to smallest. reaches_80 flags the first
--   percentile whose cumulative revenue passes 80%.
-- Insight: Revenue is concentrated: 18% of sellers (534 of 2,970) account for 80% of
--   revenue. The top 1% alone (29 sellers) generates 25.5% of revenue.

-- Revenue per seller
WITH seller_revenue AS (
    SELECT
        i.seller_id,
        SUM(i.price) AS revenue
    FROM order_items AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
    GROUP BY i.seller_id
),

-- Sort from largest to smallest and accumulate revenue
cumulative AS (
    SELECT
        seller_id,
        revenue,
        ROW_NUMBER() OVER (ORDER BY revenue DESC, seller_id ASC) AS seller_rank,
        COUNT(*) OVER () AS total_sellers,
        SUM(revenue) OVER (ORDER BY revenue DESC, seller_id ASC) AS cumulative_revenue,
        SUM(revenue) OVER () AS total_revenue
    FROM seller_revenue
),

-- Group sellers into percentiles (1 = top 1% of sellers)
curve AS (
    SELECT
        CAST(CEIL(100.0 * seller_rank / total_sellers) AS INTEGER) AS sellers_pct,
        MAX(seller_rank) AS cumulative_sellers,
        MAX(cumulative_revenue) AS cumulative_revenue,
        MAX(total_revenue) AS total_revenue
    FROM cumulative
    GROUP BY CEIL(100.0 * seller_rank / total_sellers)
)

SELECT
    sellers_pct,
    cumulative_sellers,
    ROUND(cumulative_revenue, 2) AS cumulative_revenue,
    ROUND(100.0 * cumulative_revenue / total_revenue, 2) AS cumulative_revenue_pct,
    -- First percentile where cumulative revenue reaches 80%
    sellers_pct = MIN(sellers_pct) FILTER (
        WHERE cumulative_revenue >= 0.8 * total_revenue
    ) OVER () AS reaches_80
FROM curve
ORDER BY sellers_pct;
