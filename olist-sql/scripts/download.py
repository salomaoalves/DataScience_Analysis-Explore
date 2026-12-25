"""Downloads the Olist datasets from Kaggle (via kagglehub) into data/raw/.

There are two datasets on Kaggle:
- olistbr/brazilian-ecommerce    -> 9 CSVs (orders, items, customers, ...)
- olistbr/marketing-funnel-olist -> 2 CSVs (MQLs and closed deals)

kagglehub downloads into its own cache (~/.cache/kagglehub/...); this script copies the
CSVs into data/raw/, where run_all.py looks for them.

Usage:
    python scripts/download.py          # download (or reuse the cache)
    python scripts/download.py --force  # force a new download
"""

from __future__ import annotations

import argparse
import shutil
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
RAW_DIR = ROOT / "data" / "raw"

DATASETS = {
    "olistbr/brazilian-ecommerce": [
        "olist_customers_dataset.csv",
        "olist_orders_dataset.csv",
        "olist_order_items_dataset.csv",
        "olist_order_payments_dataset.csv",
        "olist_order_reviews_dataset.csv",
        "olist_products_dataset.csv",
        "olist_sellers_dataset.csv",
        "olist_geolocation_dataset.csv",
        "product_category_name_translation.csv",
    ],
    "olistbr/marketing-funnel-olist": [
        "olist_marketing_qualified_leads_dataset.csv",
        "olist_closed_deals_dataset.csv",
    ],
}

TOKEN_HELP = """
If Kaggle asks for authentication, set up your API token:
  1. Go to https://www.kaggle.com/settings and click "Create New Token".
  2. Save the downloaded file as ~/.kaggle/kaggle.json
     (or set the KAGGLE_USERNAME and KAGGLE_KEY environment variables).
  3. On Linux/macOS: chmod 600 ~/.kaggle/kaggle.json
  4. Run again: make data
"""


def download(handle: str, files: list[str], force: bool) -> list[str]:
    """Downloads a dataset and copies the expected CSVs to data/raw/.

    Returns the files that were not found in the download.
    """
    import kagglehub

    print(f">> Downloading {handle}")
    folder = Path(kagglehub.dataset_download(handle, force_download=force))
    missing = []
    for name in files:
        # The CSV can be at the dataset root or inside a subfolder
        matches = sorted(folder.rglob(name))
        if not matches:
            missing.append(name)
            continue
        target = RAW_DIR / name
        shutil.copy2(matches[0], target)
        print(f"   {name} ({target.stat().st_size / 1e6:.1f} MB)")
    return missing


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "--force", action="store_true", help="ignore the kagglehub cache"
    )
    args = parser.parse_args()

    try:
        import kagglehub  # noqa: F401
    except ImportError:
        print("ERROR: kagglehub is not installed. Run: make setup")
        return 1

    RAW_DIR.mkdir(parents=True, exist_ok=True)
    missing = []
    for handle, files in DATASETS.items():
        try:
            missing += download(handle, files, args.force)
        except Exception as exc:  # noqa: BLE001 - show the cause and the token help
            print(f"ERROR downloading {handle}: {exc}")
            print(TOKEN_HELP)
            return 1

    if missing:
        print("\nERROR: expected files that did not come with the download:")
        for name in missing:
            print(f"  - {name}")
        return 1

    total = sum(len(files) for files in DATASETS.values())
    print(
        f"\n{total} CSVs ready in {RAW_DIR.relative_to(ROOT)}/. Next step: make build"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
