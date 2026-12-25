-- Question: Which category pairs are most often bought together in the same order?
-- Level: Advanced
-- Assumptions: Only 'delivered' orders. English category with
--   COALESCE(english, portuguese, 'unknown'). Each pair is counted once per order
--   (category_a < category_b). Orders with a single category do not form pairs.
-- Insight: Multi-category purchases are rare: only 780 of the 96,478 delivered orders
--   (0.8%) mix categories. The most common pair is bed_bath_table + furniture_decor (70
--   orders, 9.0% of multi-category orders), followed by bed_bath_table + home_confort (43).
--   Home and decor pairs dominate the ranking.

-- Distinct categories of each delivered order
WITH order_categories AS (
    SELECT DISTINCT
        i.order_id,
        i.category
    FROM vw_items AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
),

-- Orders with more than one category (the only ones that form pairs)
multi_category_orders AS (
    SELECT order_id
    FROM order_categories
    GROUP BY order_id
    HAVING COUNT(*) > 1
),

-- Category pairs inside the same order, without repetition (A < B)
pairs AS (
    SELECT
        a.order_id,
        a.category AS category_a,
        b.category AS category_b
    FROM order_categories AS a
    INNER JOIN order_categories AS b
        ON
            a.order_id = b.order_id
            AND a.category < b.category
    SEMI JOIN multi_category_orders AS m ON a.order_id = m.order_id
)

SELECT
    category_a,
    category_b,
    COUNT(*) AS orders_together,
    -- Share of all orders with more than one category
    ROUND(
        100.0 * COUNT(*) / (SELECT COUNT(*) FROM multi_category_orders), 2
    ) AS multi_category_orders_pct
FROM pairs
GROUP BY category_a, category_b
ORDER BY orders_together DESC, category_a ASC, category_b ASC
LIMIT 15;
