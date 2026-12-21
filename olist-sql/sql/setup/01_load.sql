-- Loads each Olist CSV into a DuckDB table.
-- Zip code prefixes are read as VARCHAR to keep the leading zero.
-- Paths are relative to the project root (run_all.py changes into it).

CREATE OR REPLACE TABLE customers AS
SELECT *
FROM READ_CSV_AUTO(
    'data/raw/olist_customers_dataset.csv',
    types = { 'customer_zip_code_prefix': 'VARCHAR' }
);

CREATE OR REPLACE TABLE orders AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_orders_dataset.csv');

CREATE OR REPLACE TABLE order_items AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_order_items_dataset.csv');

CREATE OR REPLACE TABLE order_payments AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_order_payments_dataset.csv');

-- review_comment_message has line breaks inside quotes: explicit quote and escape
CREATE OR REPLACE TABLE order_reviews AS
SELECT *
FROM READ_CSV_AUTO(
    'data/raw/olist_order_reviews_dataset.csv',
    quote = '"',
    escape = '"'
);

-- product_name_lenght and product_description_lenght are misspelled in the original CSV
CREATE OR REPLACE TABLE products AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_products_dataset.csv');

CREATE OR REPLACE TABLE sellers AS
SELECT *
FROM READ_CSV_AUTO(
    'data/raw/olist_sellers_dataset.csv',
    types = { 'seller_zip_code_prefix': 'VARCHAR' }
);

CREATE OR REPLACE TABLE geolocation AS
SELECT *
FROM READ_CSV_AUTO(
    'data/raw/olist_geolocation_dataset.csv',
    types = { 'geolocation_zip_code_prefix': 'VARCHAR' }
);

CREATE OR REPLACE TABLE category_translation AS
SELECT *
FROM READ_CSV_AUTO('data/raw/product_category_name_translation.csv');

CREATE OR REPLACE TABLE marketing_qualified_leads AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_marketing_qualified_leads_dataset.csv');

CREATE OR REPLACE TABLE closed_deals AS
SELECT *
FROM READ_CSV_AUTO('data/raw/olist_closed_deals_dataset.csv');
