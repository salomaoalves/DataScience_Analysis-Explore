# Diagrama ER: Olist E-commerce + Marketing Funnel

> **Status:** tipos baseados no esquema publicado no Kaggle. Falta conferir com o
> `DESCRIBE` dos CSVs reais (passo 3 do plano) e ajustar se houver diferença.

Onze tabelas, com os nomes de tabela usados em `sql/setup/01_load.sql`. As colunas
`product_name_lenght` e `product_description_lenght` mantêm o erro de digitação do
CSV original.

```mermaid
erDiagram
    customers ||--o{ orders : "faz (customer_id muda a cada pedido)"
    orders ||--|{ order_items : contem
    orders ||--o{ order_payments : "é pago com"
    orders ||--o{ order_reviews : "recebe"
    products ||--o{ order_items : "vendido como"
    sellers ||--o{ order_items : "vende"
    category_translation |o--o{ products : "traduz categoria"
    geolocation }o--o{ customers : "CEP (prefixo)"
    geolocation }o--o{ sellers : "CEP (prefixo)"
    marketing_qualified_leads ||--o| closed_deals : "converte em"
    closed_deals |o--o| sellers : "vira vendedor"

    customers {
        varchar customer_id PK
        varchar customer_unique_id "cliente real"
        varchar customer_zip_code_prefix "VARCHAR p/ manter zero"
        varchar customer_city
        varchar customer_state
    }
    orders {
        varchar order_id PK
        varchar customer_id FK
        varchar order_status
        timestamp order_purchase_timestamp
        timestamp order_approved_at
        timestamp order_delivered_carrier_date
        timestamp order_delivered_customer_date
        timestamp order_estimated_delivery_date
    }
    order_items {
        varchar order_id PK, FK
        bigint order_item_id PK
        varchar product_id FK
        varchar seller_id FK
        timestamp shipping_limit_date
        double price
        double freight_value "frete já rateado por item"
    }
    order_payments {
        varchar order_id PK, FK
        bigint payment_sequential PK
        varchar payment_type
        bigint payment_installments
        double payment_value
    }
    order_reviews {
        varchar review_id
        varchar order_id FK "pode repetir"
        bigint review_score
        varchar review_comment_title
        varchar review_comment_message "tem quebras de linha"
        timestamp review_creation_date
        timestamp review_answer_timestamp
    }
    products {
        varchar product_id PK
        varchar product_category_name FK
        bigint product_name_lenght
        bigint product_description_lenght
        bigint product_photos_qty
        bigint product_weight_g
        bigint product_length_cm
        bigint product_height_cm
        bigint product_width_cm
    }
    sellers {
        varchar seller_id PK
        varchar seller_zip_code_prefix
        varchar seller_city
        varchar seller_state
    }
    geolocation {
        varchar geolocation_zip_code_prefix "várias linhas por CEP"
        double geolocation_lat
        double geolocation_lng
        varchar geolocation_city
        varchar geolocation_state
    }
    category_translation {
        varchar product_category_name PK
        varchar product_category_name_english
    }
    marketing_qualified_leads {
        varchar mql_id PK
        date first_contact_date
        varchar landing_page_id
        varchar origin
    }
    closed_deals {
        varchar mql_id PK, FK
        varchar seller_id FK
        varchar sdr_id
        varchar sr_id
        timestamp won_date
        varchar business_segment
        varchar lead_type
        varchar lead_behaviour_profile
        boolean has_company
        boolean has_gtin
        varchar average_stock
        varchar business_type
        double declared_product_catalog_size
        double declared_monthly_revenue
    }
```

## Cardinalidades e armadilhas

| Ligação | Observação |
|---|---|
| `customers.customer_id` ↔ `orders.customer_id` | 1:1 na prática: cada pedido gera um `customer_id` novo. Para cliente único, use `customer_unique_id`. |
| `orders` ↔ `order_items` | 1:N. Agregue por `order_id` antes de juntar com pagamentos para não duplicar valores. |
| `orders` ↔ `order_payments` | 1:N (parcelas, vouchers e cartões no mesmo pedido). |
| `orders` ↔ `order_reviews` | Deveria ser 1:1, mas há pedidos com mais de uma review. A view `vw_reviews` fica com a mais recente. |
| `products.product_category_name` ↔ `category_translation` | Há categorias nulas e algumas sem tradução: `COALESCE(inglês, português, 'unknown')`. |
| Prefixos de CEP ↔ `geolocation` | N:N (vários pontos por CEP). A view `vw_geo_cep` reduz a uma coordenada média por prefixo. |
| `marketing_qualified_leads` ↔ `closed_deals` | 1:0..1. Funil de duas etapas: MQL → negócio fechado. |
| `closed_deals.seller_id` ↔ `sellers` | Nem todo vendedor do funil aparece na base de vendas (ver `sql/quality/02_chaves.sql`). |
