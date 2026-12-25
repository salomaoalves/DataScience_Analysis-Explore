"""Enriches the database with public data (APIs without a key).

Tables created in data/olist.duckdb:
- state_population : estimated population per state (IBGE, aggregates API v3)
- holidays         : national holidays from 2016 to 2018 (BrasilAPI)
- monthly_ipca     : monthly IPCA inflation, series 433 of the Central Bank SGS
                     (2016 to 2018)

Each source is independent: if one fails, the others still run.

Endpoints (the response format is described in each function):
- https://servicodados.ibge.gov.br/api/docs/agregados?versao=3
- https://brasilapi.com.br/docs#tag/Feriados-Nacionais
- https://dadosabertos.bcb.gov.br/dataset/433-indice-nacional-de-precos-ao-consumidor-amplo-ipca
"""

from __future__ import annotations

import sys
from pathlib import Path

import duckdb
import pandas as pd
import requests

ROOT = Path(__file__).resolve().parents[1]
DB_PATH = ROOT / "data" / "olist.duckdb"
TIMEOUT = 30
YEARS = [2016, 2017, 2018]

# IBGE state code -> state abbreviation (the aggregates API only returns code and name)
STATE_BY_CODE = {
    "11": "RO",
    "12": "AC",
    "13": "AM",
    "14": "RR",
    "15": "PA",
    "16": "AP",
    "17": "TO",
    "21": "MA",
    "22": "PI",
    "23": "CE",
    "24": "RN",
    "25": "PB",
    "26": "PE",
    "27": "AL",
    "28": "SE",
    "29": "BA",
    "31": "MG",
    "32": "ES",
    "33": "RJ",
    "35": "SP",
    "41": "PR",
    "42": "SC",
    "43": "RS",
    "50": "MS",
    "51": "MT",
    "52": "GO",
    "53": "DF",
}


def get_json(url: str, params: dict | None = None):
    response = requests.get(
        url, params=params, timeout=TIMEOUT, headers={"Accept": "application/json"}
    )
    response.raise_for_status()
    return response.json()


def fetch_state_population() -> pd.DataFrame:
    """Estimated population per state in 2018 (aggregate 6579, variable 9324).

    Response: list of variables -> [0]["resultados"][0]["series"], where each series
    has "localidade": {"id": "35", "nome": "São Paulo", ...} and
    "serie": {"2018": "45538936"}.
    """
    period = "2018"
    url = f"https://servicodados.ibge.gov.br/api/v3/agregados/6579/periodos/{period}/variaveis/9324"
    data = get_json(url, params={"localidades": "N3[all]"})
    rows = []
    for result in data[0]["resultados"]:
        for series in result["series"]:
            code = str(series["localidade"]["id"])
            rows.append(
                {
                    "ibge_code": code,
                    "state": STATE_BY_CODE.get(code),
                    "state_name": series["localidade"]["nome"],
                    "year": int(period),
                    "population": int(series["serie"][period]),
                }
            )
    return pd.DataFrame(rows).sort_values("state").reset_index(drop=True)


def fetch_holidays() -> pd.DataFrame:
    """National holidays per year.

    Response: list of objects {"date": "2017-01-01", "name": "...", "type": "national"}.
    """
    frames = []
    for year in YEARS:
        data = get_json(f"https://brasilapi.com.br/api/feriados/v1/{year}")
        frames.append(pd.DataFrame(data))
    df = pd.concat(frames, ignore_index=True)
    df = df.rename(
        columns={"date": "holiday_date", "name": "holiday_name", "type": "holiday_type"}
    )
    df["holiday_date"] = pd.to_datetime(df["holiday_date"]).dt.date
    return df[["holiday_date", "holiday_name", "holiday_type"]]


def fetch_monthly_ipca() -> pd.DataFrame:
    """Monthly IPCA (% per month), SGS series 433.

    Response: list of objects {"data": "01/01/2016", "valor": "1.27"} (both strings).
    """
    url = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.433/dados"
    params = {"formato": "json", "dataInicial": "01/01/2016", "dataFinal": "31/12/2018"}
    df = pd.DataFrame(get_json(url, params=params))
    df["reference_month"] = pd.to_datetime(df["data"], format="%d/%m/%Y").dt.date
    df["ipca_pct"] = pd.to_numeric(df["valor"])
    return df[["reference_month", "ipca_pct"]]


SOURCES = {
    "state_population": fetch_state_population,
    "holidays": fetch_holidays,
    "monthly_ipca": fetch_monthly_ipca,
}


def main() -> int:
    DB_PATH.parent.mkdir(parents=True, exist_ok=True)
    failures = []
    with duckdb.connect(str(DB_PATH)) as con:
        for table, fetch in SOURCES.items():
            try:
                df = fetch()
            except (requests.RequestException, KeyError, IndexError, ValueError) as exc:
                failures.append(table)
                print(f"[ERROR] {table}: {exc}")
                continue
            con.register("df_tmp", df)
            con.execute(f"CREATE OR REPLACE TABLE {table} AS SELECT * FROM df_tmp")
            con.unregister("df_tmp")
            print(f"[ok] {table}: {len(df)} rows")
    print(
        f"\n{len(SOURCES) - len(failures)} of {len(SOURCES)} sources saved "
        f"to {DB_PATH.name}"
    )
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
