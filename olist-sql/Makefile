PYTHON ?= python

.PHONY: setup data enrich build lint notebook clean all

## Instala as dependências Python
setup:
	$(PYTHON) -m pip install -r requirements.txt

## Baixa os datasets da Olist do Kaggle (kagglehub) para data/raw/
data:
	$(PYTHON) scripts/download.py

## Busca dados públicos (IBGE, BrasilAPI, BCB) e grava no DuckDB
enrich:
	$(PYTHON) scripts/enrich.py

## Carrega os CSVs, roda as checagens de qualidade e as 15 perguntas
build:
	$(PYTHON) scripts/run_all.py

## Valida o estilo das queries SQL
lint:
	sqlfluff lint sql/

## Abre o Jupyter Lab na pasta de notebooks
notebook:
	jupyter lab notebooks/

## Apaga o banco e os resultados gerados
clean:
	rm -f data/olist.duckdb data/olist.duckdb.wal
	rm -f results/*.md

## Baixa os dados e gera todos os resultados
all: data build
