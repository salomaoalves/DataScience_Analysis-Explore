PYTHON ?= python

.PHONY: setup data enrich build lint notebook clean all

## Install the Python dependencies
setup:
	$(PYTHON) -m pip install -r requirements.txt

## Download the Olist datasets from Kaggle (kagglehub) into data/raw/
data:
	$(PYTHON) scripts/download.py

## Fetch public data (IBGE, BrasilAPI, BCB) and store it in DuckDB
enrich:
	$(PYTHON) scripts/enrich.py

## Load the CSVs, run the quality checks and the 15 questions
build:
	$(PYTHON) scripts/run_all.py

## Check the SQL style
lint:
	sqlfluff lint sql/
	ruff check .
	ruff format --check .

## Open Jupyter Lab in the notebooks folder
notebook:
	jupyter lab notebooks/

## Delete the database and the generated results
clean:
	rm -f data/olist.duckdb data/olist.duckdb.wal
	rm -f results/*.md

## Download the data and build every result
all: data build
