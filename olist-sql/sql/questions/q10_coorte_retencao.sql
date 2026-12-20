-- Pergunta: Qual a retenção mensal por coorte de primeira compra?
-- Nível: Avançado
-- Premissas: Cliente = customer_unique_id (customer_id muda a cada pedido). Só pedidos
--   'delivered' dentro de vw_periodo_analise. Coorte = mês da primeira compra no
--   período. retencao_pct = clientes ativos no mês N / tamanho da coorte (mês 0 = 100%).
--   Saída em formato longo (coorte, meses_desde_primeira), pronta para heatmap.
-- Insight: <preencher após rodar com os dados reais>

-- Pedidos entregues no período, com o mês da compra
WITH pedidos_mes AS (
    SELECT DISTINCT
        v.customer_unique_id,
        CAST(DATE_TRUNC('month', v.data_compra) AS DATE) AS mes
    FROM vw_pedidos AS v
    CROSS JOIN vw_periodo_analise AS p
    WHERE
        v.order_status = 'delivered'
        AND v.data_compra >= p.mes_inicio
        AND v.data_compra < p.data_fim_exclusiva
),

-- Mês da primeira compra de cada cliente (a coorte)
primeira_compra AS (
    SELECT
        customer_unique_id,
        MIN(mes) AS coorte
    FROM pedidos_mes
    GROUP BY customer_unique_id
),

-- Clientes ativos por coorte e distância (em meses) da primeira compra
atividade AS (
    SELECT
        f.coorte,
        DATE_DIFF('month', f.coorte, m.mes) AS meses_desde_primeira,
        COUNT(DISTINCT m.customer_unique_id) AS clientes
    FROM pedidos_mes AS m
    INNER JOIN primeira_compra AS f ON m.customer_unique_id = f.customer_unique_id
    GROUP BY f.coorte, DATE_DIFF('month', f.coorte, m.mes)
)

SELECT
    coorte,
    meses_desde_primeira,
    clientes,
    -- Tamanho da coorte = clientes no mês 0
    ROUND(
        100.0 * clientes
        / FIRST_VALUE(clientes) OVER (PARTITION BY coorte ORDER BY meses_desde_primeira),
        2
    ) AS retencao_pct
FROM atividade
ORDER BY coorte, meses_desde_primeira;
