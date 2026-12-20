# olist-sql

Análise em SQL (DuckDB) de 100 mil pedidos do e-commerce brasileiro da Olist e do seu
funil de aquisição de vendedores, com 15 perguntas de negócio do básico ao avançado.

## Principais insights

> _A preencher com os números reais depois de rodar `make all`._

- _GMV e crescimento (q01)_
- _Atraso x nota da review (q07)_
- _Concentração de receita nos vendedores (q09)_
- _Recompra e retenção (q10, q12)_
- _Conversão do funil de marketing (q15)_

## Como rodar

**Pré-requisitos**
- Python 3.10+
- Token da API do Kaggle em `~/.kaggle/kaggle.json`
  ([como gerar](https://www.kaggle.com/docs/api#authentication))

```bash
make setup && make all
```

Isso instala as dependências, baixa os dois datasets para `data/raw/`, cria
`data/olist.duckdb`, roda as checagens de qualidade e salva o resultado de cada pergunta em
`results/`.

Outros alvos úteis:

| Comando | O que faz |
|---|---|
| `python scripts/run_all.py --only q07` | Roda só uma pergunta |
| `make enrich` | Grava população por UF (IBGE), feriados (BrasilAPI) e IPCA (BCB) no banco |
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
│   ├── quality/        # checagens de qualidade (qtd_problemas, ideal = 0)
│   └── questions/      # as 15 perguntas, uma query por arquivo
├── results/            # resultado de cada pergunta em markdown (gerado pelo run_all.py)
├── notebooks/          # analise.ipynb: executa os .sql via JupySQL e plota os gráficos
├── scripts/            # download.sh (Kaggle), run_all.py (pipeline), enrich.py (APIs)
├── docs/               # diagrama ER e relatório de qualidade dos dados
├── .github/workflows/  # CI: sqlfluff lint em todo push e PR
├── .sqlfluff           # regras de estilo do SQL (DuckDB, maiúsculas, 4 espaços, 100 col.)
├── Makefile            # atalhos: setup, data, build, lint, notebook, clean, all
└── requirements.txt    # dependências Python
```

### Views de apoio (`sql/setup/03_views.sql`)

| View | Para quê |
|---|---|
| `vw_pedidos` | Uma linha por pedido, com itens, frete e pagamentos agregados **antes** do join, `customer_unique_id`, UF, datas, atraso e tempo de entrega |
| `vw_itens` | Itens com a categoria em inglês (`COALESCE(inglês, português, 'unknown')`) |
| `vw_reviews` | Uma review por pedido (a mais recente) |
| `vw_geo_cep` | Uma coordenada média por prefixo de CEP, sem pontos fora do Brasil |
| `vw_periodo_analise` | Primeiro e último mês completos, para cortar as pontas das séries |

## Índice das perguntas

| # | Pergunta | Nível | Técnicas SQL | Arquivo |
|---|---|---|---|---|
| 01 | Qual o GMV mensal e o crescimento percentual mês a mês? | Básico | `DATE_TRUNC`, `LAG`, CTEs | [q01](sql/questions/q01_gmv_mensal.sql) |
| 02 | Qual o ticket médio e o frete médio por UF do cliente? | Básico | agregação pré-join, `GROUP BY` | [q02](sql/questions/q02_ticket_frete_uf.sql) |
| 03 | Quais as 10 categorias com maior receita (nomes em inglês)? | Básico | `COALESCE`, `SUM() OVER ()` | [q03](sql/questions/q03_top_categorias.sql) |
| 04 | Qual a média móvel de 7 dias do GMV diário? | Intermediário | `GENERATE_SERIES`, `ROWS BETWEEN` | [q04](sql/questions/q04_media_movel_gmv.sql) |
| 05 | Quais as 3 categorias mais vendidas em cada UF? | Intermediário | `ROW_NUMBER`, `QUALIFY` | [q05](sql/questions/q05_top3_categorias_uf.sql) |
| 06 | Quais os percentis 50, 90 e 95 do tempo de entrega por UF? | Intermediário | `QUANTILE_CONT`, `GROUPING SETS` | [q06](sql/questions/q06_percentis_entrega_uf.sql) |
| 07 | Como a nota média da review varia por faixa de atraso na entrega? | Intermediário | `CASE` em faixas, deduplicação | [q07](sql/questions/q07_atraso_vs_review.sql) |
| 08 | Como as vendas se distribuem por dia da semana e hora, e qual foi o efeito da Black Friday 2017? | Intermediário | `FILTER`, `ISODOW`, listas | [q08](sql/questions/q08_sazonalidade.sql) |
| 09 | Que % dos vendedores concentra 80% da receita? | Avançado | soma acumulada, Pareto | [q09](sql/questions/q09_pareto_vendedores.sql) |
| 10 | Qual a retenção mensal por coorte de primeira compra? | Avançado | coortes, `DATE_DIFF`, `FIRST_VALUE` | [q10](sql/questions/q10_coorte_retencao.sql) |
| 11 | Como os clientes se dividem em segmentos RFM, e quanto cada segmento representa da receita? | Avançado | `NTILE`, segmentação com `CASE` | [q11](sql/questions/q11_rfm.sql) |
| 12 | Qual a taxa de recompra e o tempo médio até o pedido seguinte? | Avançado | `LEAD`, `MEDIAN`, `FILTER` | [q12](sql/questions/q12_recompra.sql) |
| 13 | Quais pares de categorias são mais comprados juntos no mesmo pedido? | Avançado | self-join, `SEMI JOIN` | [q13](sql/questions/q13_pares_categorias.sql) |
| 14 | Como a distância entre vendedor e cliente (haversine) se relaciona com o prazo de entrega? | Avançado | haversine, `GROUP BY ALL` | [q14](sql/questions/q14_distancia_prazo.sql) |
| 15 | Qual a conversão de MQL para negócio fechado por origem e por segmento, e quanto tempo leva em média para fechar? | Avançado | `LEFT JOIN`, `UNION ALL` | [q15](sql/questions/q15_funil_marketing.sql) |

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
- **GitHub Actions**: roda o lint do SQL em todo push e pull request.
