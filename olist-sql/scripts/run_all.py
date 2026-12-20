"""Executa o pipeline SQL do projeto olist-sql.

Ordem: sql/setup/*.sql -> sql/quality/*.sql -> sql/questions/*.sql (alfabética).

- setup: carrega os CSVs, ajusta tipos e cria as views.
- quality: imprime uma tabela com as checagens e a quantidade de problemas.
- questions: salva cada resultado em results/<arquivo>.md (20 primeiras linhas).

Uso:
    python scripts/run_all.py              # roda tudo
    python scripts/run_all.py --only q07   # roda o setup e só a pergunta q07
"""

from __future__ import annotations

import argparse
import os
import sys
import time
from dataclasses import dataclass, field
from pathlib import Path

import duckdb
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
RAW_DIR = ROOT / "data" / "raw"
DB_PATH = ROOT / "data" / "olist.duckdb"
SQL_DIR = ROOT / "sql"
RESULTS_DIR = ROOT / "results"

EXPECTED_CSVS = [
    "olist_customers_dataset.csv",
    "olist_orders_dataset.csv",
    "olist_order_items_dataset.csv",
    "olist_order_payments_dataset.csv",
    "olist_order_reviews_dataset.csv",
    "olist_products_dataset.csv",
    "olist_sellers_dataset.csv",
    "olist_geolocation_dataset.csv",
    "product_category_name_translation.csv",
    "olist_marketing_qualified_leads_dataset.csv",
    "olist_closed_deals_dataset.csv",
]


@dataclass
class Summary:
    ok: list[str] = field(default_factory=list)
    failed: list[tuple[str, str]] = field(default_factory=list)

    def report(self) -> None:
        total = len(self.ok) + len(self.failed)
        print("\n" + "=" * 70)
        print(f"Resumo: {total} arquivos | {len(self.ok)} executados | "
              f"{len(self.failed)} com falha")
        for path, error in self.failed:
            print(f"  FALHOU {path}: {error.splitlines()[0]}")
        print("=" * 70)


def check_csvs() -> None:
    missing = [name for name in EXPECTED_CSVS if not (RAW_DIR / name).exists()]
    if missing:
        print("CSVs não encontrados em data/raw/:")
        for name in missing:
            print(f"  - {name}")
        print("\nRode `make data` para baixar os datasets do Kaggle.")
        sys.exit(1)


def rel(path: Path) -> str:
    return str(path.relative_to(ROOT))


def run_file(con: duckdb.DuckDBPyConnection, path: Path) -> pd.DataFrame | None:
    """Executa um arquivo SQL e devolve o resultado do último comando (se houver)."""
    sql = path.read_text(encoding="utf-8")
    result = con.execute(sql)
    if result.description is None:
        return None
    return result.df()


def to_markdown(df: pd.DataFrame) -> str:
    """Converte o DataFrame em tabela markdown legível.

    Datas sem hora, números com até 2 casas (sem notação científica), nulos como vazio
    e colunas numéricas alinhadas à direita.
    """
    df = df.copy()
    numericas = []
    for col in df.columns:
        serie = df[col]
        if pd.api.types.is_datetime64_any_dtype(serie):
            sem_hora = (serie.dropna() == serie.dropna().dt.normalize()).all()
            df[col] = serie.dt.strftime("%Y-%m-%d" if sem_hora else "%Y-%m-%d %H:%M:%S")
        elif pd.api.types.is_bool_dtype(serie):
            pass
        elif pd.api.types.is_integer_dtype(serie):
            numericas.append(col)
            df[col] = serie.map(lambda v: "" if pd.isna(v) else f"{int(v)}")
        elif pd.api.types.is_float_dtype(serie):
            numericas.append(col)
            df[col] = serie.map(lambda v: "" if pd.isna(v) else f"{v:.2f}".rstrip("0").rstrip("."))
    df = df.astype(object).where(df.notna(), "").astype(str)
    colalign = ["right" if col in numericas else "left" for col in df.columns]
    return df.to_markdown(index=False, disable_numparse=True, colalign=colalign)


def run_setup(con, summary: Summary) -> None:
    print("\n## Setup")
    for path in sorted((SQL_DIR / "setup").glob("*.sql")):
        start = time.perf_counter()
        try:
            run_file(con, path)
        except Exception as exc:  # noqa: BLE001 - queremos seguir para o próximo arquivo
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERRO] {rel(path)}\n         {exc}")
            continue
        summary.ok.append(rel(path))
        print(f"  [ok] {rel(path)} ({time.perf_counter() - start:.1f}s)")


def run_quality(con, summary: Summary) -> None:
    print("\n## Qualidade dos dados")
    for path in sorted((SQL_DIR / "quality").glob("*.sql")):
        try:
            df = run_file(con, path)
        except Exception as exc:  # noqa: BLE001
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERRO] {rel(path)}\n         {exc}")
            continue
        summary.ok.append(rel(path))
        print(f"\n### {rel(path)}")
        if df is not None:
            df["status"] = df["qtd_problemas"].map(lambda n: "ok" if n == 0 else "atenção")
            print(to_markdown(df))


def run_questions(con, summary: Summary, only: str | None) -> None:
    print("\n## Perguntas")
    RESULTS_DIR.mkdir(exist_ok=True)
    paths = sorted((SQL_DIR / "questions").glob("*.sql"))
    if only:
        paths = [p for p in paths if p.stem.startswith(only)]
        if not paths:
            print(f"  Nenhuma pergunta encontrada para --only {only}")
            summary.failed.append((f"--only {only}", "arquivo não encontrado"))
            return
    for path in paths:
        start = time.perf_counter()
        try:
            df = run_file(con, path)
        except Exception as exc:  # noqa: BLE001
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERRO] {rel(path)}\n         {exc}")
            continue
        if df is None:
            summary.failed.append((rel(path), "a query não retornou resultado"))
            print(f"  [ERRO] {rel(path)}: a query não retornou resultado")
            continue
        out = RESULTS_DIR / f"{path.stem}.md"
        header = (
            f"# {path.stem}\n\n"
            f"Fonte: `sql/questions/{path.name}`\n\n"
            f"Total de linhas: {len(df)}"
            f"{' (mostrando as 20 primeiras)' if len(df) > 20 else ''}\n\n"
        )
        out.write_text(header + to_markdown(df.head(20)) + "\n", encoding="utf-8")
        summary.ok.append(rel(path))
        print(f"  [ok] {rel(path)} -> {rel(out)} "
              f"({len(df)} linhas, {time.perf_counter() - start:.1f}s)")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--only", help="roda apenas a pergunta indicada (ex.: q07)")
    args = parser.parse_args()

    check_csvs()
    # Os caminhos dos CSVs no SQL são relativos à raiz do projeto.
    os.chdir(ROOT)

    summary = Summary()
    with duckdb.connect(str(DB_PATH)) as con:
        run_setup(con, summary)
        if not args.only:
            run_quality(con, summary)
        run_questions(con, summary, args.only)

    summary.report()
    return 1 if summary.failed else 0


if __name__ == "__main__":
    sys.exit(main())
