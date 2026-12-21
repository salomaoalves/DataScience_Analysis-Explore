-- Question: How does the distance between seller and customer (haversine) relate to
--   delivery time?
-- Level: Advanced
-- Assumptions: Only 'delivered' orders with a delivery date. Unit = (order, seller) pair:
--   an order with two sellers yields two rows with the same delivery time. Coordinates =
--   average per zip prefix (vw_geo_zip). Pairs without a customer or seller coordinate are
--   left out. Straight-line distance (haversine, Earth radius = 6,371 km), grouped in bands.
-- Insight: Distance and delivery time go together. Up to 50 km delivery takes 6.1 days on
--   average, with R$ 13.01 of freight. Beyond 2,000 km it takes 21.1 days, with R$ 39.58 of
--   freight, and the late rate rises from 4.4% to 12.0%. The estimated delivery time
--   follows distance (15.6 to 33.8 days) and is always above the real time, which explains
--   why most deliveries arrive early.

-- Delivered (order, seller) pairs, with that seller's freight in the order
WITH shipments AS (
    SELECT
        o.order_id,
        i.seller_id,
        o.customer_zip_code_prefix,
        o.delivery_days,
        o.delay_days,
        DATE_DIFF('day', o.purchased_at, o.estimated_delivery_at) AS estimated_days,
        SUM(i.freight_value) AS freight
    FROM vw_orders AS o
    INNER JOIN order_items AS i ON o.order_id = i.order_id
    WHERE
        o.order_status = 'delivered'
        AND o.delivered_at IS NOT NULL
    GROUP BY ALL
),

-- Customer and seller coordinates
shipments_geo AS (
    SELECT
        sh.*,
        gc.lat AS customer_lat,
        gc.lng AS customer_lng,
        gs.lat AS seller_lat,
        gs.lng AS seller_lng
    FROM shipments AS sh
    INNER JOIN sellers AS s ON sh.seller_id = s.seller_id
    INNER JOIN vw_geo_zip AS gc ON sh.customer_zip_code_prefix = gc.zip_prefix
    INNER JOIN vw_geo_zip AS gs ON s.seller_zip_code_prefix = gs.zip_prefix
),

-- Distance in km with the haversine formula
shipments_distance AS (
    SELECT
        *,
        2 * 6371 * ASIN(SQRT(
            POW(SIN(RADIANS(seller_lat - customer_lat) / 2), 2)
            + COS(RADIANS(customer_lat)) * COS(RADIANS(seller_lat))
            * POW(SIN(RADIANS(seller_lng - customer_lng) / 2), 2)
        )) AS distance_km
    FROM shipments_geo
),

-- Distance bands (sort_order = position in the chart)
shipments_band AS (
    SELECT
        *,
        CASE
            WHEN distance_km < 50 THEN 1
            WHEN distance_km < 200 THEN 2
            WHEN distance_km < 500 THEN 3
            WHEN distance_km < 1000 THEN 4
            WHEN distance_km < 2000 THEN 5
            ELSE 6
        END AS sort_order,
        CASE
            WHEN distance_km < 50 THEN '0-50 km'
            WHEN distance_km < 200 THEN '50-200 km'
            WHEN distance_km < 500 THEN '200-500 km'
            WHEN distance_km < 1000 THEN '500-1000 km'
            WHEN distance_km < 2000 THEN '1000-2000 km'
            ELSE '2000+ km'
        END AS distance_band
    FROM shipments_distance
)

SELECT
    sort_order,
    distance_band,
    COUNT(*) AS shipments,
    ROUND(AVG(distance_km), 0) AS avg_distance_km,
    ROUND(AVG(delivery_days), 1) AS avg_delivery_days,
    ROUND(QUANTILE_CONT(delivery_days, 0.5), 1) AS p50_delivery_days,
    ROUND(QUANTILE_CONT(delivery_days, 0.9), 1) AS p90_delivery_days,
    ROUND(AVG(estimated_days), 1) AS avg_estimated_days,
    ROUND(100.0 * AVG(CASE WHEN delay_days > 0 THEN 1 ELSE 0 END), 1) AS late_pct,
    ROUND(AVG(freight), 2) AS avg_freight
FROM shipments_band
GROUP BY sort_order, distance_band
ORDER BY sort_order;
