-- Integridade das chaves entre as tabelas.
-- Cada linha conta os registros que violam a regra descrita em "checagem".

-- order_id deve ser único em orders
SELECT
    'order_id duplicado em orders' AS checagem,
    COUNT(*) - COUNT(DISTINCT order_id) AS qtd_problemas
FROM orders
UNION ALL
-- Itens que apontam para um pedido inexistente
SELECT
    'itens sem pedido em orders' AS checagem,
    COUNT(*) AS qtd_problemas
FROM order_items AS oi
ANTI JOIN orders AS o ON oi.order_id = o.order_id
UNION ALL
-- Pedidos sem nenhum item (em geral cancelados ou indisponíveis)
SELECT
    'pedidos sem itens' AS checagem,
    COUNT(*) AS qtd_problemas
FROM orders AS o
ANTI JOIN order_items AS oi ON o.order_id = oi.order_id
UNION ALL
-- Pagamentos que apontam para um pedido inexistente
SELECT
    'pagamentos sem pedido em orders' AS checagem,
    COUNT(*) AS qtd_problemas
FROM order_payments AS op
ANTI JOIN orders AS o ON op.order_id = o.order_id
UNION ALL
-- Pedidos que receberam mais de uma review
SELECT
    'pedidos com reviews duplicadas' AS checagem,
    COUNT(*) AS qtd_problemas
FROM (
    SELECT order_id
    FROM order_reviews
    GROUP BY order_id
    HAVING COUNT(*) > 1
) AS dup
UNION ALL
-- review_id repetido (a mesma review associada a pedidos diferentes)
SELECT
    'review_id duplicado em order_reviews' AS checagem,
    COUNT(*) - COUNT(DISTINCT review_id) AS qtd_problemas
FROM order_reviews
UNION ALL
-- Itens com produto ou vendedor desconhecido
SELECT
    'itens com product_id fora de products' AS checagem,
    COUNT(*) AS qtd_problemas
FROM order_items AS oi
ANTI JOIN products AS p ON oi.product_id = p.product_id
UNION ALL
SELECT
    'itens com seller_id fora de sellers' AS checagem,
    COUNT(*) AS qtd_problemas
FROM order_items AS oi
ANTI JOIN sellers AS s ON oi.seller_id = s.seller_id
UNION ALL
-- Categorias de produto que não existem na tabela de tradução
SELECT
    'categorias sem tradução' AS checagem,
    COUNT(DISTINCT p.product_category_name) AS qtd_problemas
FROM products AS p
ANTI JOIN category_translation AS t ON p.product_category_name = t.product_category_name
WHERE p.product_category_name IS NOT NULL
UNION ALL
-- Prefixos de CEP sem coordenada na geolocalização
SELECT
    'CEPs de clientes sem geolocalização' AS checagem,
    COUNT(DISTINCT c.customer_zip_code_prefix) AS qtd_problemas
FROM customers AS c
ANTI JOIN geolocation AS g ON c.customer_zip_code_prefix = g.geolocation_zip_code_prefix
UNION ALL
SELECT
    'CEPs de vendedores sem geolocalização' AS checagem,
    COUNT(DISTINCT s.seller_zip_code_prefix) AS qtd_problemas
FROM sellers AS s
ANTI JOIN geolocation AS g ON s.seller_zip_code_prefix = g.geolocation_zip_code_prefix
UNION ALL
-- Negócios fechados cujo MQL não está na base de leads
SELECT
    'closed_deals sem MQL correspondente' AS checagem,
    COUNT(*) AS qtd_problemas
FROM closed_deals AS cd
ANTI JOIN marketing_qualified_leads AS m ON cd.mql_id = m.mql_id
UNION ALL
-- Vendedores do funil que não aparecem na base de vendedores do e-commerce
SELECT
    'closed_deals com seller_id fora de sellers' AS checagem,
    COUNT(*) AS qtd_problemas
FROM closed_deals AS cd
ANTI JOIN sellers AS s ON cd.seller_id = s.seller_id;
