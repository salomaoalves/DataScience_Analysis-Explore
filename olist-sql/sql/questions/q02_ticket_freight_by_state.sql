-- Question: What is the average ticket and average freight by customer state?
-- Level: Basic
-- Assumptions: Only 'delivered' orders. Average ticket = GMV per order (sum of item
--   price, freight excluded). Average freight = sum of the order's freight_value. Items
--   are aggregated by order_id before the join (vw_orders), so values are not duplicated.
-- Insight: SP has the lowest ticket (R$ 125.12) and the lowest freight (R$ 17.33, or 13.9%
--   of GMV), since it concentrates sellers and customers. In the North and Northeast the
--   ticket is higher and freight weighs more: PB has the highest ticket (R$ 217.77) and in
--   RR freight equals 28.1% of the product value. Expensive freight seems to discourage
--   low-value purchases in these states.

-- Delivered orders with item value and freight already aggregated
WITH delivered_orders AS (
    SELECT
        customer_state AS state,
        items_value,
        freight_value
    FROM vw_orders
    WHERE
        order_status = 'delivered'
        AND items_value IS NOT NULL
)

SELECT
    state,
    COUNT(*) AS orders,
    ROUND(AVG(items_value), 2) AS avg_ticket,
    ROUND(AVG(freight_value), 2) AS avg_freight,
    -- Freight as a share of the product value
    ROUND(100.0 * SUM(freight_value) / SUM(items_value), 1) AS freight_to_gmv_pct
FROM delivered_orders
GROUP BY state
ORDER BY avg_ticket DESC, state ASC;
