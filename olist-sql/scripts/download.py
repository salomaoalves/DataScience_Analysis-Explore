"""Baixa os datasets da Olist do Kaggle (via kagglehub) para data/raw/.

São dois datasets no Kaggle:
- olistbr/brazilian-ecommerce    -> 9 CSVs (pedidos, itens, clientes, ...)
- olistbr/marketing-funnel-olist -> 2 CSVs (MQLs e negócios fechados)

O kagglehub baixa para o cache dele (~/.cache/kagglehub/...); o script copia os
CSVs para data/raw/, onde o run_all.py procura.

Uso:
    python scripts/download.py          # baixa (ou reaproveita o cache)
    python scripts/download.py --force  # força um novo download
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

AJUDA_TOKEN = """
Se o Kaggle pedir autenticação, configure o token:
  1. Entre em https://www.kaggle.com/settings e clique em "Create New Token".
  2. Salve o arquivo baixado em ~/.kaggle/kaggle.json
     (ou defina as variáveis KAGGLE_USERNAME e KAGGLE_KEY).
  3. No Linux/macOS: chmod 600 ~/.kaggle/kaggle.json
  4. Rode de novo: make data
"""


def baixar(handle: str, arquivos: list[str], force: bool) -> list[str]:
    """Baixa um dataset e copia os CSVs esperados para data/raw/. Devolve os que faltaram."""
    import kagglehub

    print(f">> Baixando {handle}")
    pasta = Path(kagglehub.dataset_download(handle, force_download=force))
    faltando = []
    for nome in arquivos:
        # O CSV pode estar na raiz do dataset ou em uma subpasta
        encontrados = sorted(pasta.rglob(nome))
        if not encontrados:
            faltando.append(nome)
            continue
        destino = RAW_DIR / nome
        shutil.copy2(encontrados[0], destino)
        print(f"   {nome} ({destino.stat().st_size / 1e6:.1f} MB)")
    return faltando


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--force", action="store_true", help="ignora o cache do kagglehub")
    args = parser.parse_args()

    try:
        import kagglehub  # noqa: F401
    except ImportError:
        print("ERRO: kagglehub não está instalado. Rode: make setup")
        return 1

    RAW_DIR.mkdir(parents=True, exist_ok=True)
    faltando = []
    for handle, arquivos in DATASETS.items():
        try:
            faltando += baixar(handle, arquivos, args.force)
        except Exception as exc:  # noqa: BLE001 - mostra a causa e a ajuda do token
            print(f"ERRO ao baixar {handle}: {exc}")
            print(AJUDA_TOKEN)
            return 1

    if faltando:
        print("\nERRO: arquivos esperados que não vieram no download:")
        for nome in faltando:
            print(f"  - {nome}")
        return 1

    total = sum(len(arquivos) for arquivos in DATASETS.values())
    print(f"\n{total} CSVs prontos em {RAW_DIR.relative_to(ROOT)}/. Próximo passo: make build")
    return 0


if __name__ == "__main__":
    sys.exit(main())
