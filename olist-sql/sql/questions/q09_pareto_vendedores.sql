-- Pergunta: Que % dos vendedores concentra 80% da receita?
-- Nível: Avançado
-- Premissas: Receita = GMV = soma de price dos itens (sem frete), só pedidos
--   'delivered'. Considera apenas vendedores com pelo menos uma venda entregue.
--   Saída: curva de Pareto em percentis de vendedores (1% a 100%), do maior para o
--   menor. atinge_80 marca o primeiro percentil cuja receita acumulada passa de 80%.
-- Insight: A receita é concentrada: 18% dos vendedores (534 de 2.970) respondem por 80% da receita.
--   Só o top 1% (29 vendedores) gera 25,5% da receita.

-- Receita por vendedor
WITH receita_vendedor AS (
    SELECT
        i.seller_id,
        SUM(i.price) AS receita
    FROM order_items AS i
    INNER JOIN orders AS o ON i.order_id = o.order_id
    WHERE o.order_status = 'delivered'
    GROUP BY i.seller_id
),

-- Ordena do maior para o menor e acumula a receita
acumulado AS (
    SELECT
        seller_id,
        receita,
        ROW_NUMBER() OVER (ORDER BY receita DESC, seller_id ASC) AS posicao,
        COUNT(*) OVER () AS total_vendedores,
        SUM(receita) OVER (ORDER BY receita DESC, seller_id ASC) AS receita_acumulada,
        SUM(receita) OVER () AS receita_total
    FROM receita_vendedor
),

-- Agrupa os vendedores em percentis (1 = top 1% dos vendedores)
curva AS (
    SELECT
        CAST(CEIL(100.0 * posicao / total_vendedores) AS INTEGER) AS pct_vendedores,
        MAX(posicao) AS vendedores_acumulados,
        MAX(receita_acumulada) AS receita_acumulada,
        MAX(receita_total) AS receita_total
    FROM acumulado
    GROUP BY CEIL(100.0 * posicao / total_vendedores)
)

SELECT
    pct_vendedores,
    vendedores_acumulados,
    ROUND(receita_acumulada, 2) AS receita_acumulada,
    ROUND(100.0 * receita_acumulada / receita_total, 2) AS pct_receita_acumulada,
    -- Primeiro percentil em que a receita acumulada chega a 80%
    pct_vendedores = MIN(pct_vendedores) FILTER (
        WHERE receita_acumulada >= 0.8 * receita_total
    ) OVER () AS atinge_80
FROM curva
ORDER BY pct_vendedores;
