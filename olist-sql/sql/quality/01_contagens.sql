-- Contagens de linhas e nulos nas colunas principais.
-- Linhas: qtd_problemas = diferença entre o carregado e o total publicado no Kaggle.
-- Isso também valida o parse de order_reviews, que tem quebras de linha nos comentários.
-- Nulos: qtd_problemas = número de linhas com a coluna nula.

SELECT
    'linhas em customers (esperado 99441)' AS checagem,
    ABS(COUNT(*) - 99441) AS qtd_problemas
FROM customers
UNION ALL
SELECT
    'linhas em orders (esperado 99441)' AS checagem,
    ABS(COUNT(*) - 99441) AS qtd_problemas
FROM orders
UNION ALL
SELECT
    'linhas em order_items (esperado 112650)' AS checagem,
    ABS(COUNT(*) - 112650) AS qtd_problemas
FROM order_items
UNION ALL
SELECT
    'linhas em order_payments (esperado 103886)' AS checagem,
    ABS(COUNT(*) - 103886) AS qtd_problemas
FROM order_payments
UNION ALL
SELECT
    'linhas em order_reviews (esperado 99224)' AS checagem,
    ABS(COUNT(*) - 99224) AS qtd_problemas
FROM order_reviews
UNION ALL
SELECT
    'linhas em products (esperado 32951)' AS checagem,
    ABS(COUNT(*) - 32951) AS qtd_problemas
FROM products
UNION ALL
SELECT
    'linhas em sellers (esperado 3095)' AS checagem,
    ABS(COUNT(*) - 3095) AS qtd_problemas
FROM sellers
UNION ALL
SELECT
    'linhas em geolocation (esperado 1000163)' AS checagem,
    ABS(COUNT(*) - 1000163) AS qtd_problemas
FROM geolocation
UNION ALL
SELECT
    'linhas em category_translation (esperado 71)' AS checagem,
    ABS(COUNT(*) - 71) AS qtd_problemas
FROM category_translation
UNION ALL
SELECT
    'linhas em marketing_qualified_leads (esperado 8000)' AS checagem,
    ABS(COUNT(*) - 8000) AS qtd_problemas
FROM marketing_qualified_leads
UNION ALL
SELECT
    'linhas em closed_deals (esperado 842)' AS checagem,
    ABS(COUNT(*) - 842) AS qtd_problemas
FROM closed_deals
UNION ALL
SELECT
    'nulos em customers.customer_unique_id' AS checagem,
    COUNT(*) FILTER (WHERE customer_unique_id IS NULL) AS qtd_problemas
FROM customers
UNION ALL
SELECT
    'nulos em orders.customer_id' AS checagem,
    COUNT(*) FILTER (WHERE customer_id IS NULL) AS qtd_problemas
FROM orders
UNION ALL
SELECT
    'nulos em orders.order_purchase_timestamp' AS checagem,
    COUNT(*) FILTER (WHERE order_purchase_timestamp IS NULL) AS qtd_problemas
FROM orders
UNION ALL
SELECT
    'nulos em orders.order_approved_at' AS checagem,
    COUNT(*) FILTER (WHERE order_approved_at IS NULL) AS qtd_problemas
FROM orders
UNION ALL
SELECT
    'nulos em orders.order_delivered_customer_date' AS checagem,
    COUNT(*) FILTER (WHERE order_delivered_customer_date IS NULL) AS qtd_problemas
FROM orders
UNION ALL
SELECT
    'nulos em order_items.price' AS checagem,
    COUNT(*) FILTER (WHERE price IS NULL) AS qtd_problemas
FROM order_items
UNION ALL
SELECT
    'nulos em order_reviews.review_score' AS checagem,
    COUNT(*) FILTER (WHERE review_score IS NULL) AS qtd_problemas
FROM order_reviews
UNION ALL
SELECT
    'nulos em products.product_category_name' AS checagem,
    COUNT(*) FILTER (WHERE product_category_name IS NULL) AS qtd_problemas
FROM products
UNION ALL
SELECT
    'nulos em marketing_qualified_leads.origin' AS checagem,
    COUNT(*) FILTER (WHERE origin IS NULL) AS qtd_problemas
FROM marketing_qualified_leads
UNION ALL
SELECT
    'nulos em closed_deals.business_segment' AS checagem,
    COUNT(*) FILTER (WHERE business_segment IS NULL) AS qtd_problemas
FROM closed_deals;
