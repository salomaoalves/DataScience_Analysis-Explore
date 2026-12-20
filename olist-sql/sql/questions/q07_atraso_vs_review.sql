-- Pergunta: Como a nota média da review varia por faixa de atraso na entrega?
-- Nível: Intermediário
-- Premissas: Só pedidos 'delivered' com data de entrega. Atraso = dias de calendário
--   entre o prazo estimado e a entrega (negativo = adiantado). Uma review por pedido
--   (a mais recente, em vw_reviews), pois há pedidos com reviews duplicadas.
-- Insight: A nota despenca quando a entrega atrasa. Pedidos entregues mais de 7 dias antes do prazo
--   têm nota média 4,32 (63,6% de notas 5). Com 1 a 3 dias de atraso a média cai para 3,29;
--   com 4 a 7, para 2,10; e com 8 a 14 dias, para 1,67, com 70,6% de notas 1. Como 92% das
--   entregas chegam antes do prazo, os atrasos são poucos, mas concentram as notas ruins.

-- Pedidos entregues com a nota da review deduplicada
WITH pedidos_com_nota AS (
    SELECT
        p.order_id,
        p.atraso_dias,
        r.review_score
    FROM vw_pedidos AS p
    INNER JOIN vw_reviews AS r ON p.order_id = r.order_id
    WHERE
        p.order_status = 'delivered'
        AND p.data_entrega IS NOT NULL
),

-- Classifica cada pedido em uma faixa de atraso (ordem = posição no gráfico)
pedidos_por_faixa AS (
    SELECT
        review_score,
        CASE
            WHEN atraso_dias < -7 THEN 1
            WHEN atraso_dias < 0 THEN 2
            WHEN atraso_dias = 0 THEN 3
            WHEN atraso_dias <= 3 THEN 4
            WHEN atraso_dias <= 7 THEN 5
            WHEN atraso_dias <= 14 THEN 6
            ELSE 7
        END AS ordem,
        CASE
            WHEN atraso_dias < -7 THEN 'adiantado mais de 7 dias'
            WHEN atraso_dias < 0 THEN 'adiantado 1 a 7 dias'
            WHEN atraso_dias = 0 THEN 'no dia previsto'
            WHEN atraso_dias <= 3 THEN 'atraso de 1 a 3 dias'
            WHEN atraso_dias <= 7 THEN 'atraso de 4 a 7 dias'
            WHEN atraso_dias <= 14 THEN 'atraso de 8 a 14 dias'
            ELSE 'atraso de mais de 14 dias'
        END AS faixa_atraso
    FROM pedidos_com_nota
)

SELECT
    ordem,
    faixa_atraso,
    COUNT(*) AS pedidos,
    ROUND(100.0 * COUNT(*) / SUM(COUNT(*)) OVER (), 1) AS pedidos_pct,
    ROUND(AVG(review_score), 2) AS nota_media,
    ROUND(100.0 * AVG(CASE WHEN review_score = 1 THEN 1 ELSE 0 END), 1) AS nota_1_pct,
    ROUND(100.0 * AVG(CASE WHEN review_score = 5 THEN 1 ELSE 0 END), 1) AS nota_5_pct
FROM pedidos_por_faixa
GROUP BY ordem, faixa_atraso
ORDER BY ordem;
