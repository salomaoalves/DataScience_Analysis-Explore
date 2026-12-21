-- Question: What is the MQL to closed-deal conversion by origin and by segment, and how
--   long does it take on average to close?
-- Level: Advanced
-- Assumptions: Two-step funnel: MQL -> closed deal (there is no meeting step). LEFT JOIN
--   of marketing_qualified_leads with closed_deals. By origin: all MQLs in the
--   denominator, null origin = 'unknown'. By segment: business_segment only exists for
--   closed deals, so it shows the count and time to close, with no rate. Time to close =
--   won_date - first_contact_date, in days. Deals won before the first contact (a data
--   inconsistency) are left out of the time averages.
-- Insight: 10.53% of MQLs become deals (842 of 8,000). Closing has a long tail: median of
--   14 days and mean of 48.5. Among origins with volume, paid_search (12.3%) and
--   organic_search (11.8%) convert best, social (5.56%) and email (3.04%) worst. The
--   segments with the most closed deals are home_decor (105), health_beauty (93) and
--   car_accessories (77).

-- One row per MQL, with the deal data when there is one
WITH funnel AS (
    SELECT
        m.mql_id,
        COALESCE(m.origin, 'unknown') AS origin,
        COALESCE(d.business_segment, 'unknown') AS segment,
        d.mql_id IS NOT NULL AS is_won,
        CASE
            WHEN CAST(d.won_date AS DATE) >= m.first_contact_date
                THEN DATE_DIFF('day', m.first_contact_date, CAST(d.won_date AS DATE))
        END AS days_to_close
    FROM marketing_qualified_leads AS m
    LEFT JOIN closed_deals AS d ON m.mql_id = d.mql_id
),

-- Overall funnel total
total AS (
    SELECT
        'total' AS dimension,
        'all' AS group_name,
        COUNT(*) AS mqls,
        COUNT(*) FILTER (WHERE is_won) AS closed_deals,
        ROUND(100.0 * COUNT(*) FILTER (WHERE is_won) / COUNT(*), 2) AS conversion_pct,
        ROUND(AVG(days_to_close), 1) AS avg_days_to_close,
        ROUND(MEDIAN(days_to_close), 1) AS median_days_to_close
    FROM funnel
),

-- Conversion by lead origin (denominator = all MQLs of the origin)
by_origin AS (
    SELECT
        'origin' AS dimension,
        origin AS group_name,
        COUNT(*) AS mqls,
        COUNT(*) FILTER (WHERE is_won) AS closed_deals,
        ROUND(100.0 * COUNT(*) FILTER (WHERE is_won) / COUNT(*), 2) AS conversion_pct,
        ROUND(AVG(days_to_close), 1) AS avg_days_to_close,
        ROUND(MEDIAN(days_to_close), 1) AS median_days_to_close
    FROM funnel
    GROUP BY origin
),

-- Closed deals by segment (no rate: the segment only exists after closing)
by_segment AS (
    SELECT
        'segment' AS dimension,
        segment AS group_name,
        CAST(NULL AS BIGINT) AS mqls,
        COUNT(*) AS closed_deals,
        CAST(NULL AS DOUBLE) AS conversion_pct,
        ROUND(AVG(days_to_close), 1) AS avg_days_to_close,
        ROUND(MEDIAN(days_to_close), 1) AS median_days_to_close
    FROM funnel
    WHERE is_won
    GROUP BY segment
),

-- Stack the three views into a single table
result AS (
    SELECT * FROM total
    UNION ALL
    SELECT * FROM by_origin
    UNION ALL
    SELECT * FROM by_segment
)

SELECT *
FROM result
ORDER BY
    CASE dimension WHEN 'total' THEN 1 WHEN 'origin' THEN 2 ELSE 3 END,
    closed_deals DESC,
    group_name ASC;
