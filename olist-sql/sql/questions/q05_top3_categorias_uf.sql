-- Pergunta: Quais as 3 categorias mais vendidas em cada UF?
-- Nível: Intermediário
-- Premissas: "Mais vendidas" = mais itens vendidos (desempate pela receita). Só pedidos
--   'delivered'. UF do cliente. Receita = soma de price (sem frete). Categoria em inglês
--   com COALESCE(inglês, português, 'unknown').
-- Insight: health_beauty é a categoria mais vendida em 16 das 27 UFs, sobretudo no Norte, Nordeste
--   e Centro-Oeste. bed_bath_table lidera em 6 UFs do Sul e Sudeste (SP, RJ, MG, ES, RS e
--   GO), sports_leisure em 3 (MS, RR e SC) e furniture_decor em 2 (AC e PR).

-- Itens de pedidos entregues com a UF do cliente
WITH itens_uf AS (
    SELECT
        p.customer_state AS uf,
        i.categoria,
        i.price
    FROM vw_itens AS i
    INNER JOIN vw_pedidos AS p ON i.order_id = p.order_id
    WHERE p.order_status = 'delivered'
),

-- Itens e receita por UF e categoria
vendas_uf_categoria AS (
    SELECT
        uf,
        categoria,
        COUNT(*) AS itens,
        SUM(price) AS receita
    FROM itens_uf
    GROUP BY uf, categoria
)

SELECT
    uf,
    ROW_NUMBER() OVER (
        PARTITION BY uf ORDER BY itens DESC, receita DESC, categoria ASC
    ) AS ranking,
    categoria,
    itens,
    ROUND(receita, 2) AS receita,
    -- Participação da categoria nos itens vendidos na UF
    ROUND(100.0 * itens / SUM(itens) OVER (PARTITION BY uf), 1) AS participacao_itens_pct
FROM vendas_uf_categoria
QUALIFY ranking <= 3
ORDER BY uf, ranking;
