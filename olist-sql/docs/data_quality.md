# Qualidade dos dados

Checagens em `sql/quality/`. Cada query devolve `checagem` e `qtd_problemas`
(o ideal é 0). Elas rodam com `make build` e o resultado aparece no terminal.

> **Status:** as seções "Resultado" serão preenchidas com a saída do `run_all.py` sobre
> os dados reais. O "Tratamento" descreve o que o código já faz.

## 01_contagens.sql: linhas e nulos

**O que foi checado**
- Linhas carregadas em cada uma das 11 tabelas, comparadas com o total publicado no Kaggle
  (`qtd_problemas` = diferença absoluta). Isso valida o parse de `order_reviews`, cujo
  `review_comment_message` tem quebras de linha dentro de aspas.
- Nulos nas colunas principais: `customer_unique_id`, `customer_id`, datas de compra,
  aprovação e entrega, `price`, `review_score`, `product_category_name`, `origin`
  e `business_segment`.

**Resultado**

_A preencher com a saída real._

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

_A preencher com a saída real._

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

**Resultado**

_A preencher com a saída real._

**Tratamento**
- As análises de prazo usam só `delivered` com data de entrega e `dias_entrega >= 0`.
- Inconsistências de horário entre transportadora e cliente não afetam as perguntas,
  que medem compra → entrega ao cliente.

## Outras decisões

- **Prefixos de CEP como VARCHAR:** lidos com `types` no `read_csv_auto` para não perder o
  zero à esquerda (ex.: `01310`).
- **Geolocalização fora do Brasil:** `vw_geo_cep` descarta pontos fora do retângulo
  lat -34 a 6 e lng -74 a -34 antes de tirar a média por CEP.
- **Meses incompletos:** `vw_periodo_analise` mantém só os meses com pelo menos 10% da
  mediana mensal de pedidos entregues, o que corta as pontas da série.
