-- Question: What are the 3 best-selling categories in each state?
-- Level: Intermediate
-- Assumptions: "Best-selling" = most items sold (ties broken by revenue, then name).
--   Only 'delivered' orders. Customer state. Revenue = sum of price (freight excluded).
--   English category with COALESCE(english, portuguese, 'unknown').
-- Insight: health_beauty is the best-selling category in 16 of the 27 states, mostly in
--   the North, Northeast and Center-West. bed_bath_table leads in 6 states of the South
--   and Southeast (SP, RJ, MG, ES, RS and GO), sports_leisure in 3 (MS, RR and SC) and
--   furniture_decor in 2 (AC and PR).

-- Items of delivered orders with the customer state
WITH items_by_state AS (
    SELECT
        o.customer_state AS state,
        i.category,
        i.price
    FROM vw_items AS i
    INNER JOIN vw_orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
),

-- Items and revenue per state and category
sales_by_state_category AS (
    SELECT
        state,
        category,
        COUNT(*) AS items,
        SUM(price) AS revenue
    FROM items_by_state
    GROUP BY state, category
)

SELECT
    state,
    ROW_NUMBER() OVER (
        PARTITION BY state ORDER BY items DESC, revenue DESC, category ASC
    ) AS category_rank,
    category,
    items,
    ROUND(revenue, 2) AS revenue,
    -- Category share of the items sold in the state
    ROUND(100.0 * items / SUM(items) OVER (PARTITION BY state), 1) AS items_share_pct
FROM sales_by_state_category
QUALIFY category_rank <= 3
ORDER BY state, category_rank;
