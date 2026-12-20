#!/usr/bin/env bash
# Baixa os datasets da Olist do Kaggle para data/raw/.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
RAW="$ROOT/data/raw"
KAGGLE_JSON="${KAGGLE_CONFIG_DIR:-$HOME/.kaggle}/kaggle.json"

if [[ ! -f "$KAGGLE_JSON" ]]; then
    cat <<MSG
ERRO: token do Kaggle não encontrado em $KAGGLE_JSON

Como configurar:
  1. Entre em https://www.kaggle.com/settings e clique em "Create New Token".
  2. Mova o arquivo baixado para ~/.kaggle/kaggle.json:
       mkdir -p ~/.kaggle && mv ~/Downloads/kaggle.json ~/.kaggle/
  3. Restrinja as permissões:
       chmod 600 ~/.kaggle/kaggle.json
  4. Rode de novo: make data
MSG
    exit 1
fi

if ! command -v kaggle >/dev/null 2>&1; then
    echo "ERRO: Kaggle CLI não instalado. Rode: make setup"
    exit 1
fi

mkdir -p "$RAW"

echo ">> Baixando olistbr/brazilian-ecommerce"
kaggle datasets download -d olistbr/brazilian-ecommerce -p "$RAW" --unzip

echo ">> Baixando olistbr/marketing-funnel-olist"
kaggle datasets download -d olistbr/marketing-funnel-olist -p "$RAW" --unzip

echo ">> Arquivos em $RAW:"
ls -1 "$RAW"/*.csv
