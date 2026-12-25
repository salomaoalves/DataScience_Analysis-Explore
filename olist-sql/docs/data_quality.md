# Data quality

Checks live in `sql/quality/`. Each query returns `check_name` and `issue_count`
(ideally 0). They run with `make build` and the results are printed to the terminal.

Results obtained with the full CSVs (99,441 orders), running `make build`.

## 01_counts.sql: rows and nulls

**What was checked**
- Rows loaded into each of the 11 tables, compared with the totals published on Kaggle
  (`issue_count` = absolute difference). This validates the parsing of `order_reviews`, whose
  `review_comment_message` has line breaks inside quotes.
- Nulls in the main columns: `customer_unique_id`, `customer_id`, purchase, approval and
  delivery dates, `price`, `review_score`, `product_category_name`, `origin`
  and `business_segment`.

**Result**

| Check | Issues |
|---|---:|
| Rows in the 11 tables vs. Kaggle totals | 0 (all match, including the 99,224 reviews) |
| Nulls in `customer_unique_id`, `orders.customer_id`, `order_purchase_timestamp`, `price`, `review_score` | 0 |
| Nulls in `order_approved_at` | 160 |
| Nulls in `order_delivered_customer_date` | 2,965 |
| Nulls in `product_category_name` | 610 |
| Nulls in `marketing_qualified_leads.origin` | 60 |
| Nulls in `closed_deals.business_segment` | 1 |

The line breaks inside `review_comment_message` did not break the parsing: the file has
104,720 physical lines but loads exactly 99,224 records. Almost all null delivery dates
belong to orders that were never delivered (shipped, canceled, unavailable).

**Handling**
- `order_reviews` is read with `quote = '"'` and `escape = '"'`.
- Null delivery dates: delivery time analyses filter `order_status = 'delivered'` and
  `delivered_at IS NOT NULL`.
- Null category: becomes `'unknown'` in `vw_items`.
- Null `origin` and `business_segment`: become `'unknown'` in q15.

## 02_keys.sql: key integrity

**What was checked**
- Unique `order_id` in `orders`.
- Items and payments without an order; orders without items.
- Orders with more than one review and repeated `review_id`.
- Items with unknown `product_id` or `seller_id`.
- Categories without a translation.
- Customer and seller zip code prefixes without geolocation.
- `closed_deals` without a matching MQL and with a `seller_id` missing from `sellers`.

**Result**

| Check | Issues |
|---|---:|
| Duplicated `order_id` in orders | 0 |
| Items without an order / payments without an order | 0 / 0 |
| Orders without items | 775 |
| Orders with duplicated reviews | 547 |
| Repeated `review_id` (same review on different orders) | 814 |
| Items with unknown `product_id` or `seller_id` | 0 / 0 |
| Categories without a translation | 2 (`pc_gamer`, `portateis_cozinha_e_preparadores_de_alimentos`) |
| Customer zip codes without geolocation | 157 |
| Seller zip codes without geolocation | 7 |
| `closed_deals` without a matching MQL | 0 |
| `closed_deals` with a `seller_id` missing from `sellers` | 462 (of 842) |

The main keys are consistent. The weak spot is reviews: 547 orders have more than one, and
814 `review_id` values repeat across orders. More than half of the funnel's sellers
(462 of 842) do not appear in the sales data, probably because they had not sold anything
yet in the period covered by the orders dataset.

**Handling**
- Duplicated reviews: `vw_reviews` keeps the most recent review of each order
  (`QUALIFY ROW_NUMBER() ... = 1`).
- Orders without items: get a null value in `vw_orders` (LEFT JOIN) and are mostly
  canceled or unavailable, which revenue analyses already exclude.
- Categories without a translation: `COALESCE(english, portuguese, 'unknown')`.
- Zip code without geolocation: those shipments are left out of q14 (INNER JOIN with
  `vw_geo_zip`).
- Funnel sellers missing from `sellers`: q15 does not depend on that link.

## 03_dates.sql: event order

**What was checked**
- Delivery before purchase; approval before purchase; handover to the carrier before purchase.
- Delivery to the customer before handover to the carrier.
- `delivered` orders without a delivery date and undelivered orders with a delivery date.
- Estimated delivery date before purchase.
- Review answered before it was created.
- Deal won (`won_date`) before the MQL's first contact.

**Result**

| Check | Issues |
|---|---:|
| Delivery to the customer before purchase | 0 |
| Approval before purchase | 0 |
| Handover to the carrier before purchase | 166 |
| Delivery to the customer before handover to the carrier | 23 |
| `delivered` orders without a delivery date | 8 |
| Undelivered orders with a delivery date | 6 |
| Estimated delivery date before purchase | 0 |
| Review answered before it was created | 0 |
| Deal won before the MQL's first contact | 1 |

No order shows up as delivered before it was purchased, so delivery time (purchase →
customer) is reliable. The inconsistencies are in the carrier handover date (166 + 23
cases), which no question uses.

**Handling**
- Delivery time analyses only use `delivered` orders with a delivery date and
  `delivery_days >= 0`.
- Timing inconsistencies between carrier and customer do not affect the questions,
  which measure purchase → delivery to the customer.
- The 8 `delivered` orders without a delivery date are left out of delivery time analyses
  but count in revenue analyses.
- The deal won before the first contact is left out of the average time to close (q15),
  but counts as a conversion.

## Other decisions

- **Zip code prefixes as VARCHAR:** read with `types` in `read_csv_auto` to keep the
  leading zero (e.g. `01310`).
- **Geolocation outside Brazil:** `vw_geo_zip` drops 42 points outside the box
  lat -34 to 6 and lng -74 to -34 before averaging by zip code. 19,010 prefixes remain.
- **Incomplete months:** `vw_analysis_period` keeps only the months with at least 10% of the
  monthly median of delivered orders. With the real data, the period is **Jan 2017 to
  Aug 2018**. Sep 2016 (4 orders), Oct 2016 (324), Dec 2016 (1; Nov 2016 has none),
  Sep 2018 (16) and Oct 2018 (4) are dropped; no order from those last two months was
  delivered.
