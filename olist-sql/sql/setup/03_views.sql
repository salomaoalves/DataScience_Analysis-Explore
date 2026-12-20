-- Views reutilizadas pelas perguntas. Concentram as armadilhas da Olist em um só lugar:
-- agregação de itens e pagamentos antes do join, deduplicação de reviews,
-- tradução de categorias, uma coordenada por CEP e o período com meses completos.


-- vw_pedidos: uma linha por pedido, já com valores agregados.
-- GMV do pedido = valor_itens (soma de price, sem frete).
-- atraso_dias > 0 significa entregue depois do prazo estimado.
CREATE OR REPLACE VIEW vw_pedidos AS
-- Itens agregados por pedido: GMV, frete total e quantidade de itens
WITH itens_por_pedido AS (
    SELECT
        order_id,
        COUNT(*) AS qtd_itens,
        SUM(price) AS valor_itens,
        SUM(freight_value) AS valor_frete
    FROM order_items
    GROUP BY order_id
),

-- Pagamentos agregados por pedido (um pedido pode ter vários pagamentos)
pagamentos_por_pedido AS (
    SELECT
        order_id,
        SUM(payment_value) AS valor_pago
    FROM order_payments
    GROUP BY order_id
)

SELECT
    o.order_id,
    o.customer_id,
    c.customer_unique_id,
    c.customer_state,
    c.customer_zip_code_prefix,
    o.order_status,
    o.order_purchase_timestamp AS data_compra,
    o.order_approved_at AS data_aprovacao,
    o.order_delivered_carrier_date AS data_envio,
    o.order_estimated_delivery_date AS data_prevista,
    o.order_delivered_customer_date AS data_entrega,
    i.qtd_itens,
    i.valor_itens,
    i.valor_frete,
    p.valor_pago,
    -- Dias de calendário entre o prazo estimado e a entrega (positivo = atrasado)
    DATE_DIFF(
        'day',
        CAST(o.order_estimated_delivery_date AS DATE),
        CAST(o.order_delivered_customer_date AS DATE)
    ) AS atraso_dias,
    -- Tempo de entrega em dias (com fração), da compra até a entrega ao cliente
    DATE_DIFF('minute', o.order_purchase_timestamp, o.order_delivered_customer_date)
    / 1440.0 AS dias_entrega
FROM orders AS o
INNER JOIN customers AS c ON o.customer_id = c.customer_id
LEFT JOIN itens_por_pedido AS i ON o.order_id = i.order_id
LEFT JOIN pagamentos_por_pedido AS p ON o.order_id = p.order_id;


-- vw_geo_cep: uma única coordenada (média) por prefixo de CEP.
-- A tabela geolocation tem várias linhas por CEP e alguns pontos fora do Brasil,
-- que são descartados com um retângulo aproximado do território nacional.
CREATE OR REPLACE VIEW vw_geo_cep AS
SELECT
    geolocation_zip_code_prefix AS cep_prefixo,
    AVG(geolocation_lat) AS lat,
    AVG(geolocation_lng) AS lng,
    COUNT(*) AS qtd_pontos
FROM geolocation
WHERE
    geolocation_lat BETWEEN -34 AND 6
    AND geolocation_lng BETWEEN -74 AND -34
GROUP BY geolocation_zip_code_prefix;


-- vw_reviews: uma review por pedido (a mais recente), pois há pedidos com várias.
CREATE OR REPLACE VIEW vw_reviews AS
SELECT
    order_id,
    review_id,
    review_score,
    review_creation_date,
    review_answer_timestamp
FROM order_reviews
QUALIFY ROW_NUMBER() OVER (
    PARTITION BY order_id
    ORDER BY review_answer_timestamp DESC, review_creation_date DESC, review_id ASC
) = 1;


-- vw_itens: uma linha por item vendido, com a categoria em inglês.
-- COALESCE cobre categorias nulas e categorias sem tradução.
CREATE OR REPLACE VIEW vw_itens AS
SELECT
    oi.order_id,
    oi.order_item_id,
    oi.product_id,
    oi.seller_id,
    oi.price,
    oi.freight_value,
    COALESCE(
        t.product_category_name_english, p.product_category_name, 'unknown'
    ) AS categoria
FROM order_items AS oi
LEFT JOIN products AS p ON oi.product_id = p.product_id
LEFT JOIN category_translation AS t ON p.product_category_name = t.product_category_name;


-- vw_periodo_analise: primeiro e último mês com volume relevante de pedidos entregues.
-- Regra: meses com pelo menos 10% da mediana mensal de pedidos. Remove as pontas
-- incompletas da série (início em set/2016 e cauda em set-out/2018).
CREATE OR REPLACE VIEW vw_periodo_analise AS
-- Pedidos entregues por mês de compra
WITH pedidos_por_mes AS (
    SELECT
        DATE_TRUNC('month', data_compra) AS mes,
        COUNT(*) AS pedidos
    FROM vw_pedidos
    WHERE order_status = 'delivered'
    GROUP BY DATE_TRUNC('month', data_compra)
),

-- Volume mínimo para um mês ser considerado completo
limite AS (
    SELECT 0.1 * MEDIAN(pedidos) AS min_pedidos
    FROM pedidos_por_mes
)

SELECT
    CAST(MIN(m.mes) AS DATE) AS mes_inicio,
    CAST(MAX(m.mes) AS DATE) AS mes_fim,
    -- Limite superior exclusivo, útil para filtros por data
    CAST(MAX(m.mes) + INTERVAL 1 MONTH AS DATE) AS data_fim_exclusiva
FROM pedidos_por_mes AS m
CROSS JOIN limite AS l
WHERE m.pedidos >= l.min_pedidos;
