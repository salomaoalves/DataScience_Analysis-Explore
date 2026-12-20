-- Pergunta: Como os clientes se dividem em segmentos RFM, e quanto cada segmento
--   representa da receita?
-- Nível: Avançado
-- Premissas: Cliente = customer_unique_id. Só pedidos 'delivered'. Data de referência =
--   dia seguinte à última compra do dataset. R = dias desde a última compra,
--   F = número de pedidos, M = GMV (soma de price, sem frete). Scores de 1 a 5 com NTILE
--   (5 = melhor). Como a grande maioria dos clientes tem 1 pedido só, o NTILE de F
--   desempata pelo valor gasto: na prática F mede "frequência e depois valor".
--   Os segmentos usam R e FM = média de F e M arredondada (1 a 5).
-- Insight: Três segmentos concentram o valor: Campeões (16,8% dos clientes, 31,7% da receita), Em
--   risco (15,8% e 30,7%) e Leais (8,1% e 14,3%). Juntos, somam 40,7% dos clientes e 76,7%
--   da receita. Os Em risco gastam em média R$ 275,40 mas não compram há cerca de 394 dias:
--   são o principal alvo de reativação. A frequência média não passa de 1,09 em nenhum
--   segmento, então o RFM aqui separa os clientes por recência e valor.

-- Data de referência para calcular a recência
WITH referencia AS (
    SELECT CAST(MAX(data_compra) AS DATE) + 1 AS data_ref
    FROM vw_pedidos
    WHERE order_status = 'delivered'
),

-- Métricas brutas de recência, frequência e valor por cliente
metricas_cliente AS (
    SELECT
        v.customer_unique_id,
        DATE_DIFF('day', CAST(MAX(v.data_compra) AS DATE), MAX(r.data_ref)) AS recencia_dias,
        COUNT(*) AS frequencia,
        SUM(v.valor_itens) AS monetario
    FROM vw_pedidos AS v
    CROSS JOIN referencia AS r
    WHERE
        v.order_status = 'delivered'
        AND v.valor_itens IS NOT NULL
    GROUP BY v.customer_unique_id
),

-- Scores de 1 a 5 (5 = mais recente, mais frequente, maior valor).
-- customer_unique_id desempata, para o resultado não mudar entre execuções.
scores AS (
    SELECT
        *,
        NTILE(5) OVER (ORDER BY recencia_dias DESC, customer_unique_id ASC) AS r_score,
        NTILE(5) OVER (
            ORDER BY frequencia ASC, monetario ASC, customer_unique_id ASC
        ) AS f_score,
        NTILE(5) OVER (ORDER BY monetario ASC, customer_unique_id ASC) AS m_score
    FROM metricas_cliente
),

-- Score combinado de frequência e valor
scores_fm AS (
    SELECT
        *,
        CAST(ROUND((f_score + m_score) / 2.0) AS INTEGER) AS fm_score
    FROM scores
),

-- Segmentos nomeados. A ordem do CASE importa: vale a primeira regra satisfeita.
segmentos AS (
    SELECT
        *,
        CASE
            -- Compraram há pouco tempo e estão no topo de frequência e valor
            WHEN r_score >= 4 AND fm_score >= 4 THEN 'Campeões'
            -- Frequência e valor altos, recência média
            WHEN r_score = 3 AND fm_score >= 4 THEN 'Leais'
            -- Já foram bons clientes, mas não compram há muito tempo
            WHEN r_score <= 2 AND fm_score >= 4 THEN 'Em risco'
            -- Compraram recentemente, com frequência e valor médios
            WHEN r_score >= 4 AND fm_score = 3 THEN 'Potenciais leais'
            -- Compraram recentemente, com frequência e valor baixos
            WHEN r_score >= 4 AND fm_score <= 2 THEN 'Novos clientes'
            -- Recência média e frequência e valor médios ou baixos
            WHEN r_score = 3 AND fm_score <= 3 THEN 'Precisam de atenção'
            -- Antigos, com frequência e valor médios
            WHEN r_score <= 2 AND fm_score = 3 THEN 'Quase dormindo'
            -- Antigos, com frequência e valor baixos (r_score <= 2 e fm_score <= 2)
            ELSE 'Hibernando'
        END AS segmento
    FROM scores_fm
)

SELECT
    segmento,
    COUNT(*) AS clientes,
    ROUND(100.0 * COUNT(*) / SUM(COUNT(*)) OVER (), 1) AS clientes_pct,
    ROUND(SUM(monetario), 2) AS receita,
    ROUND(100.0 * SUM(monetario) / SUM(SUM(monetario)) OVER (), 1) AS receita_pct,
    ROUND(AVG(recencia_dias), 0) AS recencia_media_dias,
    ROUND(AVG(frequencia), 2) AS frequencia_media,
    ROUND(AVG(monetario), 2) AS gasto_medio
FROM segmentos
GROUP BY segmento
ORDER BY receita DESC;
