-- Pergunta: Como a distância entre vendedor e cliente (haversine) se relaciona com o
--   prazo de entrega?
-- Nível: Avançado
-- Premissas: Só pedidos 'delivered' com data de entrega. Unidade = par (pedido,
--   vendedor): um pedido com dois vendedores gera duas linhas, com o mesmo tempo de
--   entrega. Coordenadas = média por prefixo de CEP (vw_geo_cep). Pares sem coordenada
--   de cliente ou vendedor ficam de fora. Distância em linha reta (haversine, raio da
--   Terra = 6.371 km), agrupada em faixas.
-- Insight: Distância e prazo andam juntos. Até 50 km a entrega leva em média 6,1 dias, com frete
--   médio de R$ 13,01. Acima de 2.000 km leva 21,1 dias, com frete de R$ 39,58, e a taxa de
--   atraso sobe de 4,4% para 12,0%. O prazo estimado acompanha a distância (15,6 a 33,8
--   dias) e fica sempre acima do tempo real, o que explica a maioria das entregas
--   adiantadas.

-- Pares (pedido, vendedor) entregues, com o frete daquele vendedor no pedido
WITH envios AS (
    SELECT
        p.order_id,
        i.seller_id,
        p.customer_zip_code_prefix,
        p.dias_entrega,
        p.atraso_dias,
        DATE_DIFF('day', p.data_compra, p.data_prevista) AS prazo_estimado_dias,
        SUM(i.freight_value) AS frete
    FROM vw_pedidos AS p
    INNER JOIN order_items AS i ON p.order_id = i.order_id
    WHERE
        p.order_status = 'delivered'
        AND p.data_entrega IS NOT NULL
    GROUP BY ALL
),

-- Coordenadas do cliente e do vendedor
envios_geo AS (
    SELECT
        e.*,
        gc.lat AS lat_cliente,
        gc.lng AS lng_cliente,
        gs.lat AS lat_vendedor,
        gs.lng AS lng_vendedor
    FROM envios AS e
    INNER JOIN sellers AS s ON e.seller_id = s.seller_id
    INNER JOIN vw_geo_cep AS gc ON e.customer_zip_code_prefix = gc.cep_prefixo
    INNER JOIN vw_geo_cep AS gs ON s.seller_zip_code_prefix = gs.cep_prefixo
),

-- Distância em km pela fórmula de haversine
envios_distancia AS (
    SELECT
        *,
        2 * 6371 * ASIN(SQRT(
            POW(SIN(RADIANS(lat_vendedor - lat_cliente) / 2), 2)
            + COS(RADIANS(lat_cliente)) * COS(RADIANS(lat_vendedor))
            * POW(SIN(RADIANS(lng_vendedor - lng_cliente) / 2), 2)
        )) AS distancia_km
    FROM envios_geo
),

-- Faixas de distância (ordem = posição no gráfico)
envios_faixa AS (
    SELECT
        *,
        CASE
            WHEN distancia_km < 50 THEN 1
            WHEN distancia_km < 200 THEN 2
            WHEN distancia_km < 500 THEN 3
            WHEN distancia_km < 1000 THEN 4
            WHEN distancia_km < 2000 THEN 5
            ELSE 6
        END AS ordem,
        CASE
            WHEN distancia_km < 50 THEN '0-50 km'
            WHEN distancia_km < 200 THEN '50-200 km'
            WHEN distancia_km < 500 THEN '200-500 km'
            WHEN distancia_km < 1000 THEN '500-1000 km'
            WHEN distancia_km < 2000 THEN '1000-2000 km'
            ELSE '2000+ km'
        END AS faixa_distancia
    FROM envios_distancia
)

SELECT
    ordem,
    faixa_distancia,
    COUNT(*) AS envios,
    ROUND(AVG(distancia_km), 0) AS distancia_media_km,
    ROUND(AVG(dias_entrega), 1) AS dias_entrega_medio,
    ROUND(QUANTILE_CONT(dias_entrega, 0.5), 1) AS dias_entrega_p50,
    ROUND(QUANTILE_CONT(dias_entrega, 0.9), 1) AS dias_entrega_p90,
    ROUND(AVG(prazo_estimado_dias), 1) AS prazo_estimado_medio,
    ROUND(100.0 * AVG(CASE WHEN atraso_dias > 0 THEN 1 ELSE 0 END), 1) AS atrasados_pct,
    ROUND(AVG(frete), 2) AS frete_medio
FROM envios_faixa
GROUP BY ordem, faixa_distancia
ORDER BY ordem;
