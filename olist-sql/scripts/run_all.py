"""Runs the SQL pipeline of the olist-sql project.

Order: sql/setup/*.sql -> sql/quality/*.sql -> sql/questions/*.sql (alphabetical).

- setup: loads the CSVs, fixes types and creates the views.
- quality: prints a table with each check and its issue count.
- questions: saves each result to results/<file>.md (first 20 rows).

Usage:
    python scripts/run_all.py              # run everything
    python scripts/run_all.py --only q07   # run the setup and only question q07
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
        print(
            f"Summary: {total} files | {len(self.ok)} succeeded | "
            f"{len(self.failed)} failed"
        )
        for path, error in self.failed:
            print(f"  FAILED {path}: {error.splitlines()[0]}")
        print("=" * 70)


def check_csvs() -> None:
    missing = [name for name in EXPECTED_CSVS if not (RAW_DIR / name).exists()]
    if missing:
        print("CSVs not found in data/raw/:")
        for name in missing:
            print(f"  - {name}")
        print("\nRun `make data` to download the datasets from Kaggle.")
        sys.exit(1)


def rel(path: Path) -> str:
    return str(path.relative_to(ROOT))


def run_file(con: duckdb.DuckDBPyConnection, path: Path) -> pd.DataFrame | None:
    """Runs a SQL file and returns the result of its last statement (if any)."""
    sql = path.read_text(encoding="utf-8")
    result = con.execute(sql)
    if result.description is None:
        return None
    return result.df()


def to_markdown(df: pd.DataFrame) -> str:
    """Turns the DataFrame into a readable markdown table.

    Dates without time, numbers with up to 2 decimals (no scientific notation), nulls as
    empty cells and numeric columns aligned to the right.
    """
    df = df.copy()
    numeric_cols = []
    for col in df.columns:
        series = df[col]
        if pd.api.types.is_datetime64_any_dtype(series):
            date_only = (series.dropna() == series.dropna().dt.normalize()).all()
            df[col] = series.dt.strftime(
                "%Y-%m-%d" if date_only else "%Y-%m-%d %H:%M:%S"
            )
        elif pd.api.types.is_bool_dtype(series):
            pass
        elif pd.api.types.is_integer_dtype(series):
            numeric_cols.append(col)
            df[col] = series.map(lambda v: "" if pd.isna(v) else f"{int(v)}")
        elif pd.api.types.is_float_dtype(series):
            numeric_cols.append(col)
            df[col] = series.map(
                lambda v: "" if pd.isna(v) else f"{v:.2f}".rstrip("0").rstrip(".")
            )
    df = df.astype(object).where(df.notna(), "").astype(str)
    colalign = ["right" if col in numeric_cols else "left" for col in df.columns]
    return df.to_markdown(index=False, disable_numparse=True, colalign=colalign)


def run_setup(con, summary: Summary) -> None:
    print("\n## Setup")
    for path in sorted((SQL_DIR / "setup").glob("*.sql")):
        start = time.perf_counter()
        try:
            run_file(con, path)
        except Exception as exc:  # noqa: BLE001 - keep going with the next file
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERROR] {rel(path)}\n          {exc}")
            continue
        summary.ok.append(rel(path))
        print(f"  [ok] {rel(path)} ({time.perf_counter() - start:.1f}s)")


def run_quality(con, summary: Summary) -> None:
    print("\n## Data quality")
    for path in sorted((SQL_DIR / "quality").glob("*.sql")):
        try:
            df = run_file(con, path)
        except Exception as exc:  # noqa: BLE001
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERROR] {rel(path)}\n          {exc}")
            continue
        summary.ok.append(rel(path))
        print(f"\n### {rel(path)}")
        if df is not None:
            df["status"] = df["issue_count"].map(
                lambda n: "ok" if n == 0 else "warning"
            )
            print(to_markdown(df))


def run_questions(con, summary: Summary, only: str | None) -> None:
    print("\n## Questions")
    RESULTS_DIR.mkdir(exist_ok=True)
    paths = sorted((SQL_DIR / "questions").glob("*.sql"))
    if only:
        paths = [p for p in paths if p.stem.startswith(only)]
        if not paths:
            print(f"  No question found for --only {only}")
            summary.failed.append((f"--only {only}", "file not found"))
            return
    for path in paths:
        start = time.perf_counter()
        try:
            df = run_file(con, path)
        except Exception as exc:  # noqa: BLE001
            summary.failed.append((rel(path), str(exc)))
            print(f"  [ERROR] {rel(path)}\n          {exc}")
            continue
        if df is None:
            summary.failed.append((rel(path), "the query returned no result"))
            print(f"  [ERROR] {rel(path)}: the query returned no result")
            continue
        out = RESULTS_DIR / f"{path.stem}.md"
        header = (
            f"# {path.stem}\n\n"
            f"Source: `sql/questions/{path.name}`\n\n"
            f"Total rows: {len(df)}"
            f"{' (showing the first 20)' if len(df) > 20 else ''}\n\n"
        )
        out.write_text(header + to_markdown(df.head(20)) + "\n", encoding="utf-8")
        summary.ok.append(rel(path))
        print(
            f"  [ok] {rel(path)} -> {rel(out)} "
            f"({len(df)} rows, {time.perf_counter() - start:.1f}s)"
        )


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("--only", help="run only the given question (e.g. q07)")
    args = parser.parse_args()

    check_csvs()
    # CSV paths in the SQL files are relative to the project root.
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
