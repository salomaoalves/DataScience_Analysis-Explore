-- Pergunta: Qual a conversão de MQL para negócio fechado por origem e por segmento, e
--   quanto tempo leva em média para fechar?
-- Nível: Avançado
-- Premissas: Funil de duas etapas: MQL -> negócio fechado (não há etapa de reunião).
--   LEFT JOIN de marketing_qualified_leads com closed_deals. Por origem: todos os MQLs
--   no denominador, origem nula = 'unknown'. Por segmento: business_segment só existe
--   para negócios fechados, então mostra contagem e tempo até fechar, sem taxa.
--   Tempo até fechar = won_date - first_contact_date, em dias. Fechamentos com data
--   anterior ao primeiro contato (inconsistência da base) ficam fora das médias de tempo.
-- Insight: 10,53% dos MQLs viram negócio (842 de 8.000). O fechamento tem cauda longa: mediana de
--   14 dias e média de 48,5. Entre as origens com volume, paid_search (12,3%) e
--   organic_search (11,8%) convertem melhor; social (5,56%) e email (3,04%), pior. Os
--   segmentos com mais negócios fechados são home_decor (105), health_beauty (93) e
--   car_accessories (77).

-- Um registro por MQL, com os dados do fechamento quando houver
WITH funil AS (
    SELECT
        m.mql_id,
        COALESCE(m.origin, 'unknown') AS origem,
        COALESCE(d.business_segment, 'unknown') AS segmento,
        d.mql_id IS NOT NULL AS fechou,
        CASE
            WHEN CAST(d.won_date AS DATE) >= m.first_contact_date
                THEN DATE_DIFF('day', m.first_contact_date, CAST(d.won_date AS DATE))
        END AS dias_ate_fechar
    FROM marketing_qualified_leads AS m
    LEFT JOIN closed_deals AS d ON m.mql_id = d.mql_id
),

-- Total geral do funil
total AS (
    SELECT
        'total' AS dimensao,
        'todos' AS grupo,
        COUNT(*) AS mqls,
        COUNT(*) FILTER (WHERE fechou) AS negocios_fechados,
        ROUND(100.0 * COUNT(*) FILTER (WHERE fechou) / COUNT(*), 2) AS conversao_pct,
        ROUND(AVG(dias_ate_fechar), 1) AS dias_medio_ate_fechar,
        ROUND(MEDIAN(dias_ate_fechar), 1) AS dias_mediano_ate_fechar
    FROM funil
),

-- Conversão por origem do lead (denominador = todos os MQLs da origem)
por_origem AS (
    SELECT
        'origem' AS dimensao,
        origem AS grupo,
        COUNT(*) AS mqls,
        COUNT(*) FILTER (WHERE fechou) AS negocios_fechados,
        ROUND(100.0 * COUNT(*) FILTER (WHERE fechou) / COUNT(*), 2) AS conversao_pct,
        ROUND(AVG(dias_ate_fechar), 1) AS dias_medio_ate_fechar,
        ROUND(MEDIAN(dias_ate_fechar), 1) AS dias_mediano_ate_fechar
    FROM funil
    GROUP BY origem
),

-- Negócios fechados por segmento (sem taxa: o segmento só existe após o fechamento)
por_segmento AS (
    SELECT
        'segmento' AS dimensao,
        segmento AS grupo,
        CAST(NULL AS BIGINT) AS mqls,
        COUNT(*) AS negocios_fechados,
        CAST(NULL AS DOUBLE) AS conversao_pct,
        ROUND(AVG(dias_ate_fechar), 1) AS dias_medio_ate_fechar,
        ROUND(MEDIAN(dias_ate_fechar), 1) AS dias_mediano_ate_fechar
    FROM funil
    WHERE fechou
    GROUP BY segmento
),

-- Empilha as três visões em uma única tabela
resultado AS (
    SELECT * FROM total
    UNION ALL
    SELECT * FROM por_origem
    UNION ALL
    SELECT * FROM por_segmento
)

SELECT *
FROM resultado
ORDER BY
    CASE dimensao WHEN 'total' THEN 1 WHEN 'origem' THEN 2 ELSE 3 END,
    negocios_fechados DESC,
    grupo ASC;
