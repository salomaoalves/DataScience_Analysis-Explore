# q07_delay_vs_review

Source: `sql/questions/q07_delay_vs_review.sql`

Total rows: 7

|   sort_order | delay_bucket           |   orders |   orders_pct |   avg_score |   score_1_pct |   score_5_pct |
|-------------:|:-----------------------|---------:|-------------:|------------:|--------------:|--------------:|
|            1 | more than 7 days early |    70929 |           74 |        4.32 |           6.5 |          63.6 |
|            2 | 1 to 7 days early      |    17234 |           18 |         4.2 |           7.1 |          57.5 |
|            3 | on the estimated day   |     1280 |          1.3 |        4.03 |           8.5 |          50.6 |
|            4 | 1 to 3 days late       |     1852 |          1.9 |        3.29 |          25.1 |          33.2 |
|            5 | 4 to 7 days late       |     1748 |          1.8 |         2.1 |          58.6 |          14.1 |
|            6 | 8 to 14 days late      |     1446 |          1.5 |        1.67 |          70.6 |           6.8 |
|            7 | more than 14 days late |     1335 |          1.4 |        1.72 |            69 |           7.2 |
