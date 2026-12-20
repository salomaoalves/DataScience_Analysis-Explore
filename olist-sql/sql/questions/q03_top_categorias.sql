-- Pergunta: Quais as 10 categorias com maior receita (nomes em inglês)?
-- Nível: Básico
-- Premissas: Receita = GMV = soma de price dos itens (sem frete). Só pedidos
--   'delivered'. Categoria em inglês via category_translation, com
--   COALESCE(inglês, português, 'unknown') para nulas e sem tradução (vw_itens).
-- Insight: health_beauty lidera com R$ 1,23 milhão (9,3% da receita), seguida de watches_gifts (R$
--   1,17 milhão), que tem o maior preço médio do top 10 (R$ 199,04). bed_bath_table é a que
--   mais vende em itens (10.953), mas com preço médio de R$ 93,44. As 10 categorias somam
--   62,4% da receita.

-- Itens de pedidos entregues com a categoria traduzida
WITH itens_entregues AS (
    SELECT
        i.order_id,
        i.categoria,
        i.price
    FROM vw_itens AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
),

-- Receita, itens e pedidos por categoria
receita_por_categoria AS (
    SELECT
        categoria,
        COUNT(*) AS itens,
        COUNT(DISTINCT order_id) AS pedidos,
        SUM(price) AS receita
    FROM itens_entregues
    GROUP BY categoria
)

SELECT
    categoria,
    itens,
    pedidos,
    ROUND(receita, 2) AS receita,
    ROUND(receita / itens, 2) AS preco_medio_item,
    -- Participação na receita total (calculada antes do LIMIT)
    ROUND(100.0 * receita / SUM(receita) OVER (), 2) AS participacao_pct
FROM receita_por_categoria
ORDER BY receita DESC
LIMIT 10;
