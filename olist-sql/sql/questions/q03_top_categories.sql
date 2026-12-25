-- Question: Which 10 categories have the highest revenue (names in English)?
-- Level: Basic
-- Assumptions: Revenue = GMV = sum of item price (freight excluded). Only 'delivered'
--   orders. English category via category_translation, with
--   COALESCE(english, portuguese, 'unknown') for null and untranslated ones (vw_items).
-- Insight: health_beauty leads with R$ 1.23M (9.3% of revenue), followed by watches_gifts
--   (R$ 1.17M), which has the highest average price in the top 10 (R$ 199.04).
--   bed_bath_table sells the most items (10,953) but at an average price of R$ 93.44. The
--   10 categories add up to 62.4% of revenue.

-- Items of delivered orders with the translated category
WITH delivered_items AS (
    SELECT
        i.order_id,
        i.category,
        i.price
    FROM vw_items AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
),

-- Revenue, items and orders per category
revenue_by_category AS (
    SELECT
        category,
        COUNT(*) AS items,
        COUNT(DISTINCT order_id) AS orders,
        SUM(price) AS revenue
    FROM delivered_items
    GROUP BY category
)

SELECT
    category,
    items,
    orders,
    ROUND(revenue, 2) AS revenue,
    ROUND(revenue / items, 2) AS avg_item_price,
    -- Share of total revenue (computed before the LIMIT)
    ROUND(100.0 * revenue / SUM(revenue) OVER (), 2) AS revenue_share_pct
FROM revenue_by_category
ORDER BY revenue DESC, category ASC
LIMIT 10;
