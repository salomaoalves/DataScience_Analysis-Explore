# Qualidade dos dados

Checagens em `sql/quality/`. Cada query devolve `checagem` e `qtd_problemas`
(o ideal é 0). Elas rodam com `make build` e o resultado aparece no terminal.

Resultados obtidos com os CSVs completos (99.441 pedidos), rodando `make build`.

## 01_contagens.sql: linhas e nulos

**O que foi checado**
- Linhas carregadas em cada uma das 11 tabelas, comparadas com o total publicado no Kaggle
  (`qtd_problemas` = diferença absoluta). Isso valida o parse de `order_reviews`, cujo
  `review_comment_message` tem quebras de linha dentro de aspas.
- Nulos nas colunas principais: `customer_unique_id`, `customer_id`, datas de compra,
  aprovação e entrega, `price`, `review_score`, `product_category_name`, `origin`
  e `business_segment`.

**Resultado**

| Checagem | Problemas |
|---|---:|
| Linhas nas 11 tabelas vs. totais do Kaggle | 0 (todas batem, inclusive as 99.224 reviews) |
| Nulos em `customer_unique_id`, `orders.customer_id`, `order_purchase_timestamp`, `price`, `review_score` | 0 |
| Nulos em `order_approved_at` | 160 |
| Nulos em `order_delivered_customer_date` | 2.965 |
| Nulos em `product_category_name` | 610 |
| Nulos em `marketing_qualified_leads.origin` | 60 |
| Nulos em `closed_deals.business_segment` | 1 |

As quebras de linha dentro de `review_comment_message` não atrapalharam o parse: o arquivo tem
104.720 linhas físicas, mas carrega exatamente 99.224 registros. As datas de entrega nulas
são, quase todas, de pedidos que não chegaram a ser entregues (enviados, cancelados,
indisponíveis).

**Tratamento**
- `order_reviews` é lido com `quote = '"'` e `escape = '"'`.
- Datas de entrega nulas: as análises de prazo filtram `order_status = 'delivered'` e
  `data_entrega IS NOT NULL`.
- Categoria nula: vira `'unknown'` em `vw_itens`.
- `origin` e `business_segment` nulos: viram `'unknown'` em q15.

## 02_chaves.sql: integridade das chaves

**O que foi checado**
- `order_id` único em `orders`.
- Itens e pagamentos sem pedido; pedidos sem itens.
- Pedidos com mais de uma review e `review_id` repetido.
- Itens com `product_id` ou `seller_id` desconhecidos.
- Categorias sem tradução.
- Prefixos de CEP de clientes e vendedores sem geolocalização.
- `closed_deals` sem MQL correspondente e com `seller_id` fora de `sellers`.

**Resultado**

| Checagem | Problemas |
|---|---:|
| `order_id` duplicado em orders | 0 |
| Itens sem pedido / pagamentos sem pedido | 0 / 0 |
| Pedidos sem itens | 775 |
| Pedidos com reviews duplicadas | 547 |
| `review_id` repetido (mesma review em pedidos diferentes) | 814 |
| Itens com `product_id` ou `seller_id` desconhecido | 0 / 0 |
| Categorias sem tradução | 2 (`pc_gamer`, `portateis_cozinha_e_preparadores_de_alimentos`) |
| CEPs de clientes sem geolocalização | 157 |
| CEPs de vendedores sem geolocalização | 7 |
| `closed_deals` sem MQL correspondente | 0 |
| `closed_deals` com `seller_id` fora de `sellers` | 462 (de 842) |

As chaves principais estão íntegras. O ponto de atenção são as reviews: 547 pedidos têm mais
de uma, e 814 `review_id` se repetem entre pedidos. Mais da metade dos vendedores do funil
(462 de 842) não aparece na base de vendas, provavelmente porque ainda não tinham vendido
nada no período coberto pelo dataset de pedidos.

**Tratamento**
- Reviews duplicadas: `vw_reviews` fica com a review mais recente de cada pedido
  (`QUALIFY ROW_NUMBER() ... = 1`).
- Pedidos sem itens: ficam com valor nulo em `vw_pedidos` (LEFT JOIN) e são, em geral,
  cancelados ou indisponíveis, que as análises de receita já excluem.
- Categorias sem tradução: `COALESCE(inglês, português, 'unknown')`.
- CEP sem geolocalização: esses envios ficam fora de q14 (INNER JOIN com `vw_geo_cep`).
- Vendedores do funil fora de `sellers`: q15 não depende dessa ligação.

## 03_datas.sql: ordem dos eventos

**O que foi checado**
- Entrega antes da compra; aprovação antes da compra; envio à transportadora antes da compra.
- Entrega ao cliente antes do envio à transportadora.
- Pedidos `delivered` sem data de entrega e pedidos não entregues com data de entrega.
- Prazo estimado antes da compra.
- Review respondida antes de ser criada.
- Negócio fechado (`won_date`) antes do primeiro contato do MQL.

**Resultado**

| Checagem | Problemas |
|---|---:|
| Entrega ao cliente antes da compra | 0 |
| Aprovação antes da compra | 0 |
| Envio à transportadora antes da compra | 166 |
| Entrega ao cliente antes do envio à transportadora | 23 |
| Pedidos `delivered` sem data de entrega | 8 |
| Pedidos não entregues com data de entrega | 6 |
| Prazo estimado antes da compra | 0 |
| Review respondida antes de ser criada | 0 |
| Negócio fechado antes do primeiro contato do MQL | 1 |

Nenhum pedido aparece entregue antes de ser comprado, então o tempo de entrega (compra →
cliente) é confiável. As inconsistências estão na data de envio à transportadora (166 + 23
casos), que nenhuma pergunta usa.

**Tratamento**
- As análises de prazo usam só `delivered` com data de entrega e `dias_entrega >= 0`.
- Inconsistências de horário entre transportadora e cliente não afetam as perguntas,
  que medem compra → entrega ao cliente.
- Os 8 pedidos `delivered` sem data de entrega ficam fora das análises de prazo, mas
  entram nas de receita.
- O negócio fechado antes do primeiro contato fica fora das médias de tempo até fechar (q15),
  mas conta como conversão.

## Outras decisões

- **Prefixos de CEP como VARCHAR:** lidos com `types` no `read_csv_auto` para não perder o
  zero à esquerda (ex.: `01310`).
- **Geolocalização fora do Brasil:** `vw_geo_cep` descarta 42 pontos fora do retângulo
  lat -34 a 6 e lng -74 a -34 antes de tirar a média por CEP. Restam 19.010 prefixos.
- **Meses incompletos:** `vw_periodo_analise` mantém só os meses com pelo menos 10% da
  mediana mensal de pedidos entregues. Nos dados reais, o período fica de **jan/2017 a
  ago/2018**. Saem set/2016 (4 pedidos), out/2016 (324), dez/2016 (1; nov/2016 não tem
  nenhum), set/2018 (16) e out/2018 (4); nenhum pedido desses dois últimos meses foi entregue.
