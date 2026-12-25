# ER diagram: Olist E-commerce + Marketing Funnel

Columns and types confirmed with `DESCRIBE SELECT * FROM read_csv_auto(...)` on the original
CSVs: they are identical to the schema published on Kaggle.

Eleven tables, with the table names used in `sql/setup/01_load.sql`. The columns
`product_name_lenght` and `product_description_lenght` keep the typo from the
original CSV.

```mermaid
erDiagram
    customers ||--o{ orders : "places (customer_id changes on every order)"
    orders ||--|{ order_items : contains
    orders ||--o{ order_payments : "is paid with"
    orders ||--o{ order_reviews : "receives"
    products ||--o{ order_items : "sold as"
    sellers ||--o{ order_items : "sells"
    category_translation |o--o{ products : "translates category"
    geolocation }o--o{ customers : "zip code (prefix)"
    geolocation }o--o{ sellers : "zip code (prefix)"
    marketing_qualified_leads ||--o| closed_deals : "converts into"
    closed_deals |o--o| sellers : "becomes seller"

    customers {
        varchar customer_id PK
        varchar customer_unique_id "actual customer"
        varchar customer_zip_code_prefix "VARCHAR to keep leading zero"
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
        double freight_value "freight already split per item"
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
        varchar order_id FK "may repeat"
        bigint review_score
        varchar review_comment_title
        varchar review_comment_message "has line breaks"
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
        varchar geolocation_zip_code_prefix "several rows per zip code"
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

## Cardinalities and pitfalls

| Link | Note |
|---|---|
| `customers.customer_id` ↔ `orders.customer_id` | 1:1 in practice: each order creates a new `customer_id`. For unique customers, use `customer_unique_id`. |
| `orders` ↔ `order_items` | 1:N. Aggregate by `order_id` before joining with payments to avoid duplicating values. |
| `orders` ↔ `order_payments` | 1:N (installments, vouchers and cards in the same order). |
| `orders` ↔ `order_reviews` | Should be 1:1, but some orders have more than one review. The `vw_reviews` view keeps the most recent. |
| `products.product_category_name` ↔ `category_translation` | Some categories are null and some have no translation: `COALESCE(english, portuguese, 'unknown')`. |
| Zip code prefixes ↔ `geolocation` | N:N (several points per zip code). The `vw_geo_zip` view reduces it to one average coordinate per prefix. |
| `marketing_qualified_leads` ↔ `closed_deals` | 1:0..1. Two-step funnel: MQL → closed deal. |
| `closed_deals.seller_id` ↔ `sellers` | Not every funnel seller appears in the sales data (see `sql/quality/02_keys.sql`). |
