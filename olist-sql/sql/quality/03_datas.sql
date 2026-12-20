-- Consistência das datas do ciclo do pedido.
-- Cada linha conta os pedidos (ou reviews) que violam a ordem esperada dos eventos.

SELECT
    'entrega ao cliente antes da compra' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE order_delivered_customer_date < order_purchase_timestamp
UNION ALL
SELECT
    'aprovação antes da compra' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE order_approved_at < order_purchase_timestamp
UNION ALL
SELECT
    'envio à transportadora antes da compra' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE order_delivered_carrier_date < order_purchase_timestamp
UNION ALL
SELECT
    'entrega ao cliente antes do envio à transportadora' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE order_delivered_customer_date < order_delivered_carrier_date
UNION ALL
SELECT
    'pedidos delivered sem data de entrega' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE
    order_status = 'delivered'
    AND order_delivered_customer_date IS NULL
UNION ALL
SELECT
    'pedidos não delivered com data de entrega' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE
    order_status <> 'delivered'
    AND order_delivered_customer_date IS NOT NULL
UNION ALL
SELECT
    'prazo estimado antes da compra' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders
WHERE order_estimated_delivery_date < order_purchase_timestamp
UNION ALL
SELECT
    'review respondida antes de ser criada' AS checagem,
    COUNT(*) AS qtd_problemas
FROM order_reviews
WHERE review_answer_timestamp < review_creation_date
UNION ALL
SELECT
    'negócio fechado antes do primeiro contato do MQL' AS checagem,
    COUNT(*) AS qtd_problemas
FROM closed_deals AS d
INNER JOIN marketing_qualified_leads AS m ON d.mql_id = m.mql_id
WHERE CAST(d.won_date AS DATE) < m.first_contact_date;
