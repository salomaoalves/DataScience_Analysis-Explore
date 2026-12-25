#!/usr/bin/env bash
# Prints which projects need R, Python and SQL lint, as GitHub Actions outputs:
#   r_projects=["BrasilGovernamentSpend"]
#   python_projects=[]
#   sql_projects=[]
#
# Usage: changed-projects.sh <base-sha> <head-sha>
# Only files changed since the point where head branched off base are considered.
# If the base commit is unknown (new branch, force push), every project is linted.
#
# To add a project to the CI, add its folder name to the list of each language it uses.
set -euo pipefail

# Projects and the languages they use
R_PROJECTS="BrasilGovernamentSpend CompanyFinancialHealth HumanResources"
PYTHON_PROJECTS="CompanySales HumanResources WashHandsProject olist-sql"
SQL_PROJECTS="olist-sql"

# A change to the lint setup of a language re-lints every project of that language
R_CONFIG='^(\.lintr|\.github/scripts/lint-r\.R|\.github/scripts/changed-projects\.sh|\.github/workflows/lint\.yml)$'
PYTHON_CONFIG='^(ruff\.toml|\.github/scripts/changed-projects\.sh|\.github/workflows/lint\.yml)$'
SQL_CONFIG='^(\.sqlfluff|\.github/scripts/changed-projects\.sh|\.github/workflows/lint\.yml)$'

base="${1:-}"
head="${2:-HEAD}"

lint_all=false
changed=""
if [[ -z "$base" || "$base" =~ ^0+$ ]] || ! git cat-file -e "${base}^{commit}" 2>/dev/null; then
    echo "Base commit unknown: linting every project" >&2
    lint_all=true
else
    # Three dots: diff against the merge base, so changes made on base after the
    # branch was created are not counted
    changed="$(git diff --name-only "${base}...${head}")"
fi

# select_projects <projects> <config regex>: prints the projects to lint, as a JSON array
select_projects() {
    local projects="$1" config="$2" selected=()
    if [[ "$lint_all" == true ]] || grep -qE "$config" <<<"$changed"; then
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
echo "sql_projects=$(select_projects "$SQL_PROJECTS" "$SQL_CONFIG")"
