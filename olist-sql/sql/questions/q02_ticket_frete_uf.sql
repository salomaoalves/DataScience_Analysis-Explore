-- Pergunta: Qual o ticket médio e o frete médio por UF do cliente?
-- Nível: Básico
-- Premissas: Só pedidos 'delivered'. Ticket médio = GMV por pedido (soma de price dos
--   itens, sem frete). Frete médio = soma de freight_value do pedido. Itens agregados por
--   order_id antes do join (vw_pedidos), para não duplicar valores.
-- Insight: SP tem o menor ticket (R$ 125,12) e o menor frete (R$ 17,33, ou 13,9% do GMV), por
--   concentrar vendedores e clientes. No Norte e no Nordeste o ticket é maior e o frete pesa
--   mais: PB tem o maior ticket (R$ 217,77) e em RR o frete equivale a 28,1% do valor dos
--   produtos. Frete caro parece inibir compras de baixo valor nessas UFs.

-- Pedidos entregues com valor dos itens e frete já agregados
WITH pedidos_entregues AS (
    SELECT
        customer_state AS uf,
        valor_itens,
        valor_frete
    FROM vw_pedidos
    WHERE
        order_status = 'delivered'
        AND valor_itens IS NOT NULL
)

SELECT
    uf,
    COUNT(*) AS pedidos,
    ROUND(AVG(valor_itens), 2) AS ticket_medio,
    ROUND(AVG(valor_frete), 2) AS frete_medio,
    -- Peso do frete sobre o valor dos produtos
    ROUND(100.0 * SUM(valor_frete) / SUM(valor_itens), 1) AS frete_sobre_gmv_pct
FROM pedidos_entregues
GROUP BY uf
ORDER BY ticket_medio DESC;
