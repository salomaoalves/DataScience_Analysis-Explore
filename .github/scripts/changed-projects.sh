#!/usr/bin/env bash
# Prints which projects need R lint and which need Python lint, as GitHub Actions outputs:
#   r_projects=["BrasilGovernamentSpend"]
#   python_projects=[]
#
# Usage: changed-projects.sh <base-sha> <head-sha>
# If the base commit is unknown (new branch, force push), every project is linted.
set -euo pipefail

# Projects and the languages they use (olist-sql has its own workflow)
R_PROJECTS="BrasilGovernamentSpend CompanyFinancialHealth HumanResources"
PYTHON_PROJECTS="CompanySales HumanResources WashHandsProject"

# A change to the lint setup of a language re-lints every project of that language
R_CONFIG='^(\.lintr|\.github/scripts/lint-r\.R|\.github/scripts/changed-projects\.sh|\.github/workflows/lint\.yml)$'
PYTHON_CONFIG='^(ruff\.toml|\.github/scripts/changed-projects\.sh|\.github/workflows/lint\.yml)$'

base="${1:-}"
head="${2:-HEAD}"

if [[ -z "$base" || "$base" =~ ^0+$ ]] || ! git cat-file -e "${base}^{commit}" 2>/dev/null; then
    echo "Base commit unknown: linting every project" >&2
    changed=".lintr
ruff.toml"
else
    changed="$(git diff --name-only "$base" "$head")"
fi

# select <projects> <config regex>: prints the projects that changed, as a JSON array
select_projects() {
    local projects="$1" config="$2" selected=()
    if grep -qE "$config" <<<"$changed"; then
        read -ra selected <<<"$projects"
    else
        for project in $projects; do
            if grep -q "^${project}/" <<<"$changed"; then
                selected+=("$project")
            fi
        done
    fi
    if ((${#selected[@]} == 0)); then
        echo "[]"
    else
        printf '%s\n' "${selected[@]}" | jq -R . | jq -sc .
    fi
}

echo "r_projects=$(select_projects "$R_PROJECTS" "$R_CONFIG")"
echo "python_projects=$(select_projects "$PYTHON_PROJECTS" "$PYTHON_CONFIG")"
