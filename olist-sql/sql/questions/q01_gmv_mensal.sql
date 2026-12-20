-- Pergunta: Qual o GMV mensal e o crescimento percentual mês a mês?
-- Nível: Básico
-- Premissas: GMV = soma de price dos itens (sem frete). Só pedidos com
--   order_status = 'delivered', pelo mês da compra. Série cortada em vw_periodo_analise
--   (meses com pelo menos 10% da mediana mensal de pedidos), o que exclui as pontas
--   incompletas de 2016 e de set-out/2018.
-- Insight: <preencher após rodar com os dados reais>

-- GMV e pedidos por mês de compra, só pedidos entregues
WITH gmv_por_mes AS (
    SELECT
        CAST(DATE_TRUNC('month', data_compra) AS DATE) AS mes,
        COUNT(*) AS pedidos,
        SUM(valor_itens) AS gmv
    FROM vw_pedidos
    WHERE order_status = 'delivered'
    GROUP BY DATE_TRUNC('month', data_compra)
),

-- Mantém só os meses completos
gmv_periodo AS (
    SELECT g.*
    FROM gmv_por_mes AS g
    CROSS JOIN vw_periodo_analise AS p
    WHERE g.mes BETWEEN p.mes_inicio AND p.mes_fim
)

SELECT
    mes,
    pedidos,
    ROUND(gmv, 2) AS gmv,
    ROUND(gmv / pedidos, 2) AS ticket_medio,
    -- Variação em relação ao mês anterior (nula no primeiro mês da série)
    ROUND(100.0 * (gmv / LAG(gmv) OVER (ORDER BY mes) - 1), 2) AS crescimento_pct
FROM gmv_periodo
ORDER BY mes;
