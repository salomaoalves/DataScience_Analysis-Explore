-- Pergunta: Qual a taxa de recompra e o tempo médio até o pedido seguinte?
-- Nível: Avançado
-- Premissas: Cliente = customer_unique_id. Só pedidos 'delivered'. Taxa de recompra =
--   clientes com 2+ pedidos / total de clientes. O intervalo é medido entre pedidos
--   consecutivos do mesmo cliente (LEAD). Pedidos feitos no mesmo dia aparecem à parte,
--   porque costumam ser o mesmo carrinho dividido, e não uma recompra de fato.
-- Insight: Só 3,0% dos clientes (2.801 de 93.358) fizeram mais de um pedido entregue. Dos 3.120
--   intervalos entre pedidos, 922 são no mesmo dia (carrinho dividido). Excluindo esses, o
--   pedido seguinte vem em média após 112,3 dias (mediana de 71,4).

-- Pedidos entregues com a data do pedido seguinte do mesmo cliente
WITH pedidos_cliente AS (
    SELECT
        customer_unique_id,
        data_compra,
        LEAD(data_compra) OVER (
            PARTITION BY customer_unique_id ORDER BY data_compra
        ) AS data_proximo_pedido
    FROM vw_pedidos
    WHERE order_status = 'delivered'
),

-- Intervalos (em dias) entre um pedido e o seguinte
intervalos AS (
    SELECT DATE_DIFF('minute', data_compra, data_proximo_pedido) / 1440.0 AS dias_ate_proximo
    FROM pedidos_cliente
    WHERE data_proximo_pedido IS NOT NULL
),

-- Quantidade de pedidos por cliente
pedidos_por_cliente AS (
    SELECT
        customer_unique_id,
        COUNT(*) AS pedidos
    FROM pedidos_cliente
    GROUP BY customer_unique_id
),

-- Resumo de clientes e recompra
resumo_clientes AS (
    SELECT
        COUNT(*) AS clientes,
        COUNT(*) FILTER (WHERE pedidos >= 2) AS clientes_com_recompra,
        SUM(pedidos) AS pedidos
    FROM pedidos_por_cliente
),

-- Resumo dos intervalos, separando os pedidos do mesmo dia
resumo_intervalos AS (
    SELECT
        COUNT(*) AS intervalos,
        COUNT(*) FILTER (WHERE dias_ate_proximo < 1) AS intervalos_mesmo_dia,
        AVG(dias_ate_proximo) FILTER (WHERE dias_ate_proximo >= 1) AS dias_medio,
        MEDIAN(dias_ate_proximo) FILTER (WHERE dias_ate_proximo >= 1) AS dias_mediano
    FROM intervalos
)

SELECT
    c.clientes,
    c.pedidos,
    c.clientes_com_recompra,
    ROUND(100.0 * c.clientes_com_recompra / c.clientes, 2) AS taxa_recompra_pct,
    i.intervalos,
    i.intervalos_mesmo_dia,
    ROUND(i.dias_medio, 1) AS dias_medio_ate_proximo,
    ROUND(i.dias_mediano, 1) AS dias_mediano_ate_proximo
FROM resumo_clientes AS c
CROSS JOIN resumo_intervalos AS i;
