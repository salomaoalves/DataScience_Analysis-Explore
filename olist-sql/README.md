# olist-sql

Análise em SQL (DuckDB) de 100 mil pedidos do e-commerce brasileiro da Olist e do seu
funil de aquisição de vendedores, com 15 perguntas de negócio do básico ao avançado.

## Principais insights

- **Crescimento forte, depois platô.** O GMV mensal foi de R$ 111,8 mil (jan/2017) para
  R$ 838,6 mil (ago/2018). De jan a ago/2018 somou R$ 7,22 milhões, 141% acima do mesmo
  período de 2017, mas em 2018 oscilou entre R$ 826 mil e R$ 978 mil por mês. A Black Friday
  (24/11/2017) foi o maior dia da série, com 1.147 pedidos, 7,1 vezes uma sexta comum de
  novembro. ([q01](sql/questions/q01_monthly_gmv.sql), [q08](sql/questions/q08_seasonality.sql))
- **Atraso derruba a nota.** Entregas mais de 7 dias antes do prazo têm nota média 4,32; com
  8 a 14 dias de atraso a média cai para 1,67, e 70,6% das notas são 1. Como 92% dos pedidos
  chegam antes do prazo, os poucos atrasos concentram as avaliações ruins.
  ([q07](sql/questions/q07_delay_vs_review.sql))
- **Receita concentrada nos vendedores.** 18% dos vendedores (534 de 2.970) geram 80% da
  receita, e o top 1% sozinho gera 25,5%. ([q09](sql/questions/q09_seller_pareto.sql))
- **Quase ninguém volta.** Só 3,0% dos clientes fizeram mais de um pedido, e a retenção no mês
  seguinte à primeira compra fica entre 0,18% e 0,72%, conforme a coorte. Quem volta leva em
  média 112 dias (mediana de 71). ([q10](sql/questions/q10_cohort_retention.sql),
  [q12](sql/questions/q12_repurchase.sql))
- **Funil de vendedores converte 10,5%.** De 8.000 MQLs, 842 viraram negócio, com mediana de
  14 dias até fechar. Busca paga (12,3%) e orgânica (11,8%) convertem mais que o dobro de
  social (5,6%) e quatro vezes mais que email (3,0%).
  ([q15](sql/questions/q15_marketing_funnel.sql))

## Como rodar

**Pré-requisitos**
- Python 3.10+
- Acesso ao Kaggle: o download usa o [`kagglehub`](https://github.com/Kaggle/kagglehub). Se ele
  pedir autenticação, salve o token em `~/.kaggle/kaggle.json`
  ([como gerar](https://www.kaggle.com/docs/api#authentication))

```bash
make setup && make all
```

Isso instala as dependências, baixa os dois datasets do Kaggle (9 CSVs do e-commerce e 2 do
funil) e copia os 11 arquivos do cache do `kagglehub` para `data/raw/`. Depois, cria
`data/olist.duckdb`, roda as checagens de qualidade e salva o resultado de cada pergunta em
[`results/`](results/). O pipeline completo leva poucos segundos.

Outros alvos úteis:

| Comando | O que faz |
|---|---|
| `python scripts/run_all.py --only q07` | Roda só uma pergunta |
| `make enrich` | Grava população por UF (IBGE), feriados (BrasilAPI) e IPCA (BCB) no banco, nas tabelas `state_population`, `holidays` e `monthly_ipca` |
| `make lint` | Valida o estilo do SQL com sqlfluff |
| `make notebook` | Abre o Jupyter Lab com o notebook de gráficos |
| `make clean` | Apaga o banco e os resultados |

## Dados

- [Brazilian E-Commerce Public Dataset by Olist](https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce):
  pedidos de 2016 a 2018, com itens, pagamentos, reviews, produtos, vendedores e
  geolocalização.
- [Marketing Funnel by Olist](https://www.kaggle.com/datasets/olistbr/marketing-funnel-olist):
  8 mil leads qualificados (MQLs) e os negócios fechados com vendedores.
- Diagrama ER e armadilhas das ligações: [`docs/er_diagram.md`](docs/er_diagram.md).

## Estrutura do projeto

```
olist-sql/
├── data/
│   └── raw/            # CSVs do Kaggle (fora do git); olist.duckdb é criado em data/
├── sql/
│   ├── setup/          # carga dos CSVs, ajuste de tipos e views reutilizáveis
│   ├── quality/        # checagens de qualidade (issue_count, ideal = 0)
│   └── questions/      # as 15 perguntas, uma query por arquivo
├── results/            # resultado de cada pergunta em markdown (gerado pelo run_all.py)
├── notebooks/          # analysis.ipynb: executa os .sql via JupySQL e plota os gráficos
├── scripts/            # download.py (kagglehub), run_all.py (pipeline), enrich.py (APIs)
├── docs/               # diagrama ER e relatório de qualidade dos dados
├── .sqlfluff           # regras de estilo do SQL (DuckDB, maiúsculas, 4 espaços, 100 col.)
├── Makefile            # atalhos: setup, data, build, lint, notebook, clean, all
└── requirements.txt    # dependências Python
```

### Views de apoio (`sql/setup/03_views.sql`)

| View | Para quê |
|---|---|
| `vw_orders` | Uma linha por pedido, com itens, frete e pagamentos agregados **antes** do join, `customer_unique_id`, UF, datas, atraso e tempo de entrega |
| `vw_items` | Itens com a categoria em inglês (`COALESCE(inglês, português, 'unknown')`) |
| `vw_reviews` | Uma review por pedido (a mais recente) |
| `vw_geo_zip` | Uma coordenada média por prefixo de CEP, sem pontos fora do Brasil |
| `vw_analysis_period` | Primeiro e último mês completos, para cortar as pontas das séries |

## Índice das perguntas

| # | Pergunta | Nível | Técnicas SQL | Arquivo |
|---|---|---|---|---|
| 01 | Qual o GMV mensal e o crescimento percentual mês a mês? | Básico | `DATE_TRUNC`, `LAG`, CTEs | [q01](sql/questions/q01_monthly_gmv.sql) |
| 02 | Qual o ticket médio e o frete médio por UF do cliente? | Básico | agregação pré-join, `GROUP BY` | [q02](sql/questions/q02_ticket_freight_by_state.sql) |
| 03 | Quais as 10 categorias com maior receita (nomes em inglês)? | Básico | `COALESCE`, `SUM() OVER ()` | [q03](sql/questions/q03_top_categories.sql) |
| 04 | Qual a média móvel de 7 dias do GMV diário? | Intermediário | `GENERATE_SERIES`, `ROWS BETWEEN` | [q04](sql/questions/q04_gmv_moving_average.sql) |
| 05 | Quais as 3 categorias mais vendidas em cada UF? | Intermediário | `ROW_NUMBER`, `QUALIFY` | [q05](sql/questions/q05_top3_categories_by_state.sql) |
| 06 | Quais os percentis 50, 90 e 95 do tempo de entrega por UF? | Intermediário | `QUANTILE_CONT`, `GROUPING SETS` | [q06](sql/questions/q06_delivery_percentiles_by_state.sql) |
| 07 | Como a nota média da review varia por faixa de atraso na entrega? | Intermediário | `CASE` em faixas, deduplicação | [q07](sql/questions/q07_delay_vs_review.sql) |
| 08 | Como as vendas se distribuem por dia da semana e hora, e qual foi o efeito da Black Friday 2017? | Intermediário | `FILTER`, `ISODOW`, listas | [q08](sql/questions/q08_seasonality.sql) |
| 09 | Que % dos vendedores concentra 80% da receita? | Avançado | soma acumulada, Pareto | [q09](sql/questions/q09_seller_pareto.sql) |
| 10 | Qual a retenção mensal por coorte de primeira compra? | Avançado | coortes, `DATE_DIFF`, `FIRST_VALUE` | [q10](sql/questions/q10_cohort_retention.sql) |
| 11 | Como os clientes se dividem em segmentos RFM, e quanto cada segmento representa da receita? | Avançado | `NTILE`, segmentação com `CASE` | [q11](sql/questions/q11_rfm.sql) |
| 12 | Qual a taxa de recompra e o tempo médio até o pedido seguinte? | Avançado | `LEAD`, `MEDIAN`, `FILTER` | [q12](sql/questions/q12_repurchase.sql) |
| 13 | Quais pares de categorias são mais comprados juntos no mesmo pedido? | Avançado | self-join, `SEMI JOIN` | [q13](sql/questions/q13_category_pairs.sql) |
| 14 | Como a distância entre vendedor e cliente (haversine) se relaciona com o prazo de entrega? | Avançado | haversine, `GROUP BY ALL` | [q14](sql/questions/q14_distance_vs_delivery.sql) |
| 15 | Qual a conversão de MQL para negócio fechado por origem e por segmento, e quanto tempo leva em média para fechar? | Avançado | `LEFT JOIN`, `UNION ALL` | [q15](sql/questions/q15_marketing_funnel.sql) |

Todas as queries seguem as mesmas premissas: receita e entrega só com
`order_status = 'delivered'`, GMV = soma de `price` (sem frete), cliente =
`customer_unique_id`, e itens e pagamentos agregados por pedido antes de qualquer join.

## Qualidade dos dados

Checagens de contagens, chaves e datas, com resultado e tratamento de cada uma:
[`docs/data_quality.md`](docs/data_quality.md).

## Stack

- **DuckDB**: banco analítico embutido, sem servidor, que lê CSV e Parquet nativamente e,
  por ser colunar, agrega milhões de linhas em segundos num notebook comum.
- **Python** (pandas, requests): orquestração do pipeline e enriquecimento com APIs públicas.
- **JupySQL**: executa os arquivos `.sql` dentro do notebook, sem duplicar queries.
- **sqlfluff**: padroniza o estilo do SQL (dialeto DuckDB).
- **GitHub Actions**: roda o lint do SQL em todo push e pull request que altera `olist-sql/`
  (workflow em [`.github/workflows/olist-sql-ci.yml`](../.github/workflows/olist-sql-ci.yml),
  na raiz do repositório).
