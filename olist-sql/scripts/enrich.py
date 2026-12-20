"""Enriquece o banco com dados públicos (APIs sem chave).

Tabelas criadas em data/olist.duckdb:
- populacao_uf : população estimada por UF (IBGE, API de agregados v3)
- feriados     : feriados nacionais de 2016 a 2018 (BrasilAPI)
- ipca_mensal  : IPCA mensal, série 433 do SGS do Banco Central (2016 a 2018)

Cada fonte é independente: se uma falhar, as outras continuam.

Endpoints (formato de resposta descrito em cada função):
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
ANOS = [2016, 2017, 2018]

# Código IBGE da UF -> sigla (a API de agregados devolve só o código e o nome)
UF_POR_CODIGO = {
    "11": "RO", "12": "AC", "13": "AM", "14": "RR", "15": "PA", "16": "AP", "17": "TO",
    "21": "MA", "22": "PI", "23": "CE", "24": "RN", "25": "PB", "26": "PE", "27": "AL",
    "28": "SE", "29": "BA", "31": "MG", "32": "ES", "33": "RJ", "35": "SP", "41": "PR",
    "42": "SC", "43": "RS", "50": "MS", "51": "MT", "52": "GO", "53": "DF",
}


def get_json(url: str, params: dict | None = None):
    response = requests.get(url, params=params, timeout=TIMEOUT,
                            headers={"Accept": "application/json"})
    response.raise_for_status()
    return response.json()


def fetch_populacao_uf() -> pd.DataFrame:
    """População estimada por UF em 2018 (agregado 6579, variável 9324).

    Resposta: lista de variáveis -> [0]["resultados"][0]["series"], onde cada série tem
    "localidade": {"id": "35", "nome": "São Paulo", ...} e "serie": {"2018": "45538936"}.
    """
    periodo = "2018"
    url = (f"https://servicodados.ibge.gov.br/api/v3/agregados/6579/periodos/{periodo}"
           "/variaveis/9324")
    data = get_json(url, params={"localidades": "N3[all]"})
    linhas = []
    for resultado in data[0]["resultados"]:
        for serie in resultado["series"]:
            codigo = str(serie["localidade"]["id"])
            linhas.append({
                "codigo_ibge": codigo,
                "uf": UF_POR_CODIGO.get(codigo),
                "nome_uf": serie["localidade"]["nome"],
                "ano": int(periodo),
                "populacao": int(serie["serie"][periodo]),
            })
    return pd.DataFrame(linhas).sort_values("uf").reset_index(drop=True)


def fetch_feriados() -> pd.DataFrame:
    """Feriados nacionais por ano.

    Resposta: lista de objetos {"date": "2017-01-01", "name": "...", "type": "national"}.
    """
    frames = []
    for ano in ANOS:
        data = get_json(f"https://brasilapi.com.br/api/feriados/v1/{ano}")
        frames.append(pd.DataFrame(data))
    df = pd.concat(frames, ignore_index=True)
    df = df.rename(columns={"date": "data", "name": "nome", "type": "tipo"})
    df["data"] = pd.to_datetime(df["data"]).dt.date
    return df[["data", "nome", "tipo"]]


def fetch_ipca_mensal() -> pd.DataFrame:
    """IPCA mensal (% a.m.), série SGS 433.

    Resposta: lista de objetos {"data": "01/01/2016", "valor": "1.27"} (ambos texto).
    """
    url = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.433/dados"
    params = {"formato": "json", "dataInicial": "01/01/2016", "dataFinal": "31/12/2018"}
    df = pd.DataFrame(get_json(url, params=params))
    df["mes"] = pd.to_datetime(df["data"], format="%d/%m/%Y").dt.date
    df["ipca_pct"] = pd.to_numeric(df["valor"])
    return df[["mes", "ipca_pct"]]


FONTES = {
    "populacao_uf": fetch_populacao_uf,
    "feriados": fetch_feriados,
    "ipca_mensal": fetch_ipca_mensal,
}


def main() -> int:
    DB_PATH.parent.mkdir(parents=True, exist_ok=True)
    falhas = []
    with duckdb.connect(str(DB_PATH)) as con:
        for tabela, fetch in FONTES.items():
            try:
                df = fetch()
            except (requests.RequestException, KeyError, IndexError, ValueError) as exc:
                falhas.append(tabela)
                print(f"[ERRO] {tabela}: {exc}")
                continue
            con.register("df_tmp", df)
            con.execute(f"CREATE OR REPLACE TABLE {tabela} AS SELECT * FROM df_tmp")
            con.unregister("df_tmp")
            print(f"[ok] {tabela}: {len(df)} linhas")
    print(f"\n{len(FONTES) - len(falhas)} de {len(FONTES)} fontes gravadas em {DB_PATH.name}")
    return 1 if falhas else 0


if __name__ == "__main__":
    sys.exit(main())
