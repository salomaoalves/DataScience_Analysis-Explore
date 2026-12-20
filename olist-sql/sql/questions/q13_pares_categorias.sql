-- Pergunta: Quais pares de categorias são mais comprados juntos no mesmo pedido?
-- Nível: Avançado
-- Premissas: Só pedidos 'delivered'. Categoria em inglês com
--   COALESCE(inglês, português, 'unknown'). Cada par é contado uma vez por pedido
--   (categoria_a < categoria_b). Pedidos com uma única categoria não formam pares.
-- Insight: Compras de várias categorias são raras: só 780 dos 96.478 pedidos entregues (0,8%)
--   misturam categorias. O par mais comum é bed_bath_table + furniture_decor (70 pedidos,
--   9,0% dos multicategoria), seguido de bed_bath_table + home_confort (43). Os pares de
--   casa e decoração dominam o ranking.

-- Categorias distintas de cada pedido entregue
WITH categorias_pedido AS (
    SELECT DISTINCT
        i.order_id,
        i.categoria
    FROM vw_itens AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
),

-- Pedidos com mais de uma categoria (os únicos que geram pares)
pedidos_multicategoria AS (
    SELECT order_id
    FROM categorias_pedido
    GROUP BY order_id
    HAVING COUNT(*) > 1
),

-- Pares de categorias dentro do mesmo pedido, sem repetição (A < B)
pares AS (
    SELECT
        a.order_id,
        a.categoria AS categoria_a,
        b.categoria AS categoria_b
    FROM categorias_pedido AS a
    INNER JOIN categorias_pedido AS b
        ON
            a.order_id = b.order_id
            AND a.categoria < b.categoria
    SEMI JOIN pedidos_multicategoria AS m ON a.order_id = m.order_id
)

SELECT
    categoria_a,
    categoria_b,
    COUNT(*) AS pedidos_juntos,
    -- Participação no total de pedidos com mais de uma categoria
    ROUND(
        100.0 * COUNT(*) / (SELECT COUNT(*) FROM pedidos_multicategoria), 2
    ) AS pct_pedidos_multicategoria
FROM pares
GROUP BY categoria_a, categoria_b
ORDER BY pedidos_juntos DESC, categoria_a ASC, categoria_b ASC
LIMIT 15;
