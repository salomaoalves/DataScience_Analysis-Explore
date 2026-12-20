-- Pergunta: Quais os percentis 50, 90 e 95 do tempo de entrega por UF?
-- Nível: Intermediário
-- Premissas: Só pedidos 'delivered' com data de entrega preenchida. Tempo de entrega =
--   dias (com fração) entre a compra e a entrega ao cliente. Percentis com quantile_cont.
--   A linha 'BR' traz o total do país (GROUPING SETS).
-- Insight: No Brasil, metade dos pedidos chega em até 10,2 dias e 95% em até 29,3 dias. A diferença
--   regional é grande: em SP o p50 é 7,2 dias, contra 25,9 no AM; RR tem p95 de 71,2 dias.
--   Lento não significa atrasado: AM tem só 2,8% de atrasos (o prazo prometido é folgado),
--   enquanto AL lidera os atrasos com 21,4%.

-- Pedidos entregues com o tempo de entrega calculado
WITH entregas AS (
    SELECT
        customer_state AS uf,
        dias_entrega,
        atraso_dias
    FROM vw_pedidos
    WHERE
        order_status = 'delivered'
        AND data_entrega IS NOT NULL
        AND dias_entrega >= 0
)

SELECT
    COALESCE(uf, 'BR') AS uf,
    COUNT(*) AS pedidos,
    ROUND(QUANTILE_CONT(dias_entrega, 0.50), 1) AS p50_dias,
    ROUND(QUANTILE_CONT(dias_entrega, 0.90), 1) AS p90_dias,
    ROUND(QUANTILE_CONT(dias_entrega, 0.95), 1) AS p95_dias,
    -- Fração dos pedidos entregues depois do prazo estimado
    ROUND(100.0 * AVG(CASE WHEN atraso_dias > 0 THEN 1 ELSE 0 END), 1) AS atrasados_pct
FROM entregas
GROUP BY GROUPING SETS ((uf), ())
ORDER BY GROUPING(uf), p50_dias DESC;
