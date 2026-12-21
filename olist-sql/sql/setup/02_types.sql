-- Enforces TIMESTAMP (or DATE) on the date columns.
-- read_csv_auto usually infers them correctly, but an explicit cast keeps the
-- pipeline independent of type inference. Casting a column that is already a
-- TIMESTAMP is a no-op, so this script can run any number of times.

ALTER TABLE orders ALTER COLUMN order_purchase_timestamp SET DATA TYPE TIMESTAMP;
ALTER TABLE orders ALTER COLUMN order_approved_at SET DATA TYPE TIMESTAMP;
ALTER TABLE orders ALTER COLUMN order_delivered_carrier_date SET DATA TYPE TIMESTAMP;
ALTER TABLE orders ALTER COLUMN order_delivered_customer_date SET DATA TYPE TIMESTAMP;
ALTER TABLE orders ALTER COLUMN order_estimated_delivery_date SET DATA TYPE TIMESTAMP;

ALTER TABLE order_items ALTER COLUMN shipping_limit_date SET DATA TYPE TIMESTAMP;

ALTER TABLE order_reviews ALTER COLUMN review_creation_date SET DATA TYPE TIMESTAMP;
ALTER TABLE order_reviews ALTER COLUMN review_answer_timestamp SET DATA TYPE TIMESTAMP;

ALTER TABLE marketing_qualified_leads ALTER COLUMN first_contact_date SET DATA TYPE DATE;

ALTER TABLE closed_deals ALTER COLUMN won_date SET DATA TYPE TIMESTAMP;
