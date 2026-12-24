# DataScience_Analysis-Explore
Projects related with Data Analysis and Data Explore

## Continuous integration (lint)

Every push and pull request runs a lint workflow
([`.github/workflows/lint.yml`](.github/workflows/lint.yml)) that checks the **style and
syntax** of the R, Python and SQL code. Nothing is executed: the code is only read,
so the checks take seconds and need neither the datasets nor the analysis packages.

Only the projects that changed are checked, and only for the languages they use:

| Project | R lint | Python lint | SQL lint |
|---|:---:|:---:|:---:|
| BrasilGovernamentSpend | ✓ | | |
| CompanyFinancialHealth | ✓ | | |
| CompanySales | | ✓ | |
| HumanResources | ✓ | ✓ | |
| WashHandsProject | | ✓ | |
| olist-sql | | ✓ | ✓ |

### Flow

Example: a push that changes `HumanResources/main.ipynb`. A project with SQL also gets an
`SQL lint (...)` job, in parallel with the others.

```
push / pull request
   │
   ▼
┌──────────────────────────────┐
│ Job 1: Find changed projects │  ← always runs (a few seconds)
│  runs changed-projects.sh    │
└──────────────────────────────┘
   │  output: r_projects=["HumanResources"]
   │          python_projects=["HumanResources"]
   ▼
┌─────────────────────────────┐   ┌─────────────────────────────────┐
│ R lint (HumanResources)     │   │ Python lint (HumanResources)    │  ← run in parallel
│  1. checks out the code     │   │  1. checks out the code         │
│  2. installs R + lintr      │   │  2. installs Python + ruff      │
│  3. lint-r.R HumanResources │   │  3. ruff check HumanResources   │
│                             │   │  4. ruff format --check ...     │
└─────────────────────────────┘   └─────────────────────────────────┘
   │                                  │
   ▼                                  ▼
 ✅ or ❌ on the PR                 ✅ or ❌ on the PR
```

1. **Trigger:** any push or pull request starts the workflow.
2. **Find changed projects:** checks out the repository with its full history and runs
   [`changed-projects.sh`](.github/scripts/changed-projects.sh). The script lists the files
   changed since the branch left its base (the merge base, so later changes on `main` are
   not counted), matches them against the project table above and outputs one list per
   language: the projects that need R, Python and SQL lint.
3. **Lint jobs:** one job per project and language, created from those lists (a GitHub
   Actions *matrix*):
   - if three Python projects changed, three `Python lint (...)` jobs run in parallel;
   - if a list is empty, that language's job is skipped;
   - `fail-fast: false`: when one project fails, the others still run, so every problem
     shows up at once.
4. **Result:** each job becomes a ✅ or ❌ check on the pull request. The ❌ log shows the
   file, the line and the rule that failed.

Special cases:

| What changed | What runs |
|---|---|
| `.lintr` | R lint on **every** R project (the rules changed for all of them) |
| `ruff.toml` | Python lint on **every** Python project |
| `.sqlfluff` | SQL lint on **every** SQL project |
| The workflow or `changed-projects.sh` | Every language, on every project |
| `lint-r.R` | R lint on every R project |
| A new branch (no base to compare with) | Every language, on every project |
| Only files outside the projects (e.g. this README) | Job 1 only; the lint jobs are skipped |

The CI never changes your files: it only reads them and reports. That is why it runs
`ruff format --check` (which only checks) and not `ruff format` (which rewrites).

### What is checked

**R** ([`lintr`](https://lintr.r-lib.org/) 3.1.1, rules in [`.lintr`](.lintr)): the lintr
defaults, among them:
- the file must parse (no syntax errors);
- lines up to 80 characters;
- `snake_case` names (`total_subs`, not `totalSubs` or `total.subs`);
- `<-` for assignment, spaces around operators and after commas, double quotes;
- `TRUE`/`FALSE` instead of `T`/`F`, `seq_along(x)` instead of `1:length(x)`.

**Python** ([`ruff`](https://docs.astral.sh/ruff/) 0.16.9, rules in [`ruff.toml`](ruff.toml)):
- `ruff check`: syntax errors, unused imports and variables (`F`), pycodestyle style
  (`E`, `W`, lines up to 88 characters), import order (`I`) and naming (`N`). Uppercase `X`
  names (`X`, `X_train`) are allowed, following the scikit-learn convention for feature
  matrices;
- `ruff format --check`: the code must match ruff's formatting (the same style as
  `black`).

**SQL** ([`sqlfluff`](https://docs.sqlfluff.com/) 4.6.1, rules in [`.sqlfluff`](.sqlfluff)):
- the DuckDB dialect, with the files read as plain SQL (no templating);
- uppercase keywords, functions, literals and types; lowercase identifiers;
- 4-space indentation and lines up to 100 characters;
- every other sqlfluff rule, except the SELECT column order (`ST06`) and `SELECT *`
  (`AM04`), which analytical queries use on purpose.

Any finding fails the job.

### Running the checks locally

Fixing before the commit keeps the CI green. The same rule files are used locally, since
`lintr`, `ruff` and `sqlfluff` find `.lintr`, `ruff.toml` and `.sqlfluff` on their own.

R, in the R console or RStudio:

```r
install.packages(c("lintr", "styler"))
lintr::lint("HumanResources/RH-Analytics.R")       # report
styler::style_file("HumanResources/RH-Analytics.R") # auto-fix formatting
```

Python:

```bash
pip install ruff==0.16.9
```
```bash
ruff check .        # report
```
```bash
ruff check --fix .  # auto-fix what can be fixed safely
```
```bash
ruff format .       # auto-format
```

SQL:

```bash
pip install sqlfluff==4.6.1
```
```bash
sqlfluff lint olist-sql   # report
```
```bash
sqlfluff fix olist-sql    # auto-fix what can be fixed
```

`styler`, `ruff format` and `sqlfluff fix` fix spacing, quotes, capitalisation and
indentation. Long strings, comments and variable names have to be fixed by hand.

### Adding a project to the CI

Add the folder name to the list of each language it uses, at the top of
[`.github/scripts/changed-projects.sh`](.github/scripts/changed-projects.sh):

```bash
R_PROJECTS="BrasilGovernamentSpend CompanyFinancialHealth HumanResources"
PYTHON_PROJECTS="CompanySales HumanResources WashHandsProject olist-sql"
SQL_PROJECTS="olist-sql"
```

### Files

| File | Role |
|---|---|
| [`.github/workflows/lint.yml`](.github/workflows/lint.yml) | The workflow: when it runs and which jobs it creates |
| [`.github/scripts/changed-projects.sh`](.github/scripts/changed-projects.sh) | Lists the changed projects per language; holds the project table |
| [`.github/scripts/lint-r.R`](.github/scripts/lint-r.R) | Runs `lintr` on a project's `.R` / `.Rmd` files and fails on any finding |
| [`.lintr`](.lintr) | R lint rules, read by `lintr` |
| [`ruff.toml`](ruff.toml) | Python lint and format rules, read by `ruff` |
| [`.sqlfluff`](.sqlfluff) | SQL lint rules, read by `sqlfluff` |
