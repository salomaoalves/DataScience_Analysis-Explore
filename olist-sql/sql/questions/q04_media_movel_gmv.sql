-- Pergunta: Qual a média móvel de 7 dias do GMV diário?
-- Nível: Intermediário
-- Premissas: GMV = soma de price dos itens (sem frete), só pedidos 'delivered', pelo dia
--   da compra. Período de vw_periodo_analise (só meses completos: jan/2017 a ago/2018
--   na base real). Dias sem venda entram
--   com GMV 0 (calendário completo). A média móvel só aparece a partir do 7º dia.
-- Insight: A Black Friday (24/11/2017) é o maior dia da série: 1.147 pedidos e R$ 149,9 mil de GMV,
--   2,5 vezes o segundo maior dia (25/11/2017, R$ 59,9 mil). A média móvel de 7 dias atinge
--   o máximo em 29/11/2017 (R$ 61,6 mil). Fora desse evento, os dias mais fortes ficam perto
--   de R$ 55 mil (ex.: 16/05/2018). Os últimos dias de ago/2018 têm poucos pedidos porque a
--   base termina ali.

-- Calendário com todos os dias do período analisado
WITH calendario AS (
    SELECT
        CAST(
            UNNEST(
                GENERATE_SERIES(
                    CAST(mes_inicio AS TIMESTAMP),
                    CAST(data_fim_exclusiva AS TIMESTAMP) - INTERVAL 1 DAY,
                    INTERVAL 1 DAY
                )
            ) AS DATE
        ) AS dia
    FROM vw_periodo_analise
),

-- GMV e pedidos por dia de compra
gmv_por_dia AS (
    SELECT
        CAST(data_compra AS DATE) AS dia,
        COUNT(*) AS pedidos,
        SUM(valor_itens) AS gmv
    FROM vw_pedidos
    WHERE order_status = 'delivered'
    GROUP BY CAST(data_compra AS DATE)
),

-- Junta o calendário com as vendas, preenchendo dias vazios com zero
serie_diaria AS (
    SELECT
        c.dia,
        COALESCE(g.pedidos, 0) AS pedidos,
        COALESCE(g.gmv, 0) AS gmv
    FROM calendario AS c
    LEFT JOIN gmv_por_dia AS g ON c.dia = g.dia
)

SELECT
    dia,
    pedidos,
    ROUND(gmv, 2) AS gmv,
    -- Média dos últimos 7 dias, incluindo o dia corrente
    CASE
        WHEN ROW_NUMBER() OVER (ORDER BY dia) >= 7
            THEN ROUND(
                AVG(gmv) OVER (ORDER BY dia ROWS BETWEEN 6 PRECEDING AND CURRENT ROW), 2
            )
    END AS gmv_media_movel_7d
FROM serie_diaria
ORDER BY dia;
