-- Pergunta: Como as vendas se distribuem por dia da semana e hora, e qual foi o efeito
--   da Black Friday 2017?
-- Nível: Intermediário
-- Premissas: Pedidos 'delivered', pela data/hora da compra (horário do dataset).
--   Distribuição em todo o histórico, com as horas agrupadas em 4 turnos.
--   Black Friday 2017 = 24/11/2017. "Semana da BF" = 20 a 26/11/2017 (segunda a
--   domingo). As colunas bf_* comparam, para cada dia da semana, os pedidos da semana
--   da BF com a média dos mesmos dias da semana no resto de novembro/2017.
-- Insight: As compras se concentram no início da semana (segunda tem 16,3% dos pedidos, sábado só
--   10,9%) e à tarde (12h-17h, 38,5% dos pedidos). Na semana da Black Friday 2017, a sexta
--   (24/11) teve 1.147 pedidos, 7,14 vezes a média das outras sextas de novembro. Sábado e
--   domingo ficaram 3,66 e 2,47 vezes acima. De segunda a quarta daquela semana as vendas
--   ficaram abaixo da média (0,85 a 0,99 vez): o consumidor esperou a sexta.

-- Pedidos entregues com dia da semana (1 = segunda) e hora da compra
WITH pedidos AS (
    SELECT
        data_compra,
        ISODOW(data_compra) AS dia_semana_num,
        HOUR(data_compra) AS hora
    FROM vw_pedidos
    WHERE order_status = 'delivered'
),

-- Distribuição de todo o histórico por dia da semana e turno
distribuicao AS (
    SELECT
        dia_semana_num,
        COUNT(*) FILTER (WHERE hora BETWEEN 0 AND 5) AS madrugada_0h_5h,
        COUNT(*) FILTER (WHERE hora BETWEEN 6 AND 11) AS manha_6h_11h,
        COUNT(*) FILTER (WHERE hora BETWEEN 12 AND 17) AS tarde_12h_17h,
        COUNT(*) FILTER (WHERE hora BETWEEN 18 AND 23) AS noite_18h_23h,
        COUNT(*) AS total_pedidos
    FROM pedidos
    GROUP BY dia_semana_num
),

-- Pedidos por dia em novembro de 2017, marcando a semana da Black Friday
novembro_2017 AS (
    SELECT
        CAST(data_compra AS DATE) AS dia,
        ANY_VALUE(dia_semana_num) AS dia_semana_num,
        CAST(data_compra AS DATE) BETWEEN DATE '2017-11-20' AND DATE '2017-11-26'
            AS semana_bf,
        COUNT(*) AS pedidos
    FROM pedidos
    WHERE data_compra >= DATE '2017-11-01' AND data_compra < DATE '2017-12-01'
    GROUP BY CAST(data_compra AS DATE)
),

-- Para cada dia da semana: pedidos na semana da BF x média do resto do mês
comparacao_bf AS (
    SELECT
        dia_semana_num,
        SUM(pedidos) FILTER (WHERE semana_bf) AS bf_semana_pedidos,
        AVG(pedidos) FILTER (WHERE NOT semana_bf) AS bf_media_outras_semanas
    FROM novembro_2017
    GROUP BY dia_semana_num
)

SELECT
    d.dia_semana_num,
    ['segunda', 'terça', 'quarta', 'quinta', 'sexta', 'sábado', 'domingo'][d.dia_semana_num]
        AS dia_semana,
    d.madrugada_0h_5h,
    d.manha_6h_11h,
    d.tarde_12h_17h,
    d.noite_18h_23h,
    d.total_pedidos,
    ROUND(100.0 * d.total_pedidos / SUM(d.total_pedidos) OVER (), 1) AS total_pct,
    b.bf_semana_pedidos,
    ROUND(b.bf_media_outras_semanas, 1) AS bf_media_outras_semanas,
    -- Quantas vezes a semana da BF vendeu em relação a um dia comum de novembro
    ROUND(b.bf_semana_pedidos / b.bf_media_outras_semanas, 2) AS bf_multiplicador
FROM distribuicao AS d
LEFT JOIN comparacao_bf AS b ON d.dia_semana_num = b.dia_semana_num
ORDER BY d.dia_semana_num;
