# Data quality

> **Template.** Copy this file to `docs/data_quality.md` and replace every `<...>`.
> The lines starting with `>` explain how to fill each part: delete them when done.
> The numbers come from the check queries; the reading of each result and the decision
> on how to handle it are analysis, written by hand.

Checks live in `sql/quality/`. Each query returns `check_name` and `issue_count`
(ideally 0). They run with `<command>` and the results are printed to the terminal.

Results obtained with `<data version: files, row count or download date>`, running
`<command>`.

> **How to fill:** write one query per check, all with the same two columns, joined with
> `UNION ALL` so each file returns one row per check:
> ```sql
> SELECT '<what is wrong>' AS check_name, COUNT(*) AS issue_count
> FROM <table>
> WHERE <condition that finds the problem>
> ```
> Name each check after the problem it finds (`orders without items`), so that
> `issue_count = 0` reads as "no problem".

## 01_counts.sql: rows and nulls

> **How to fill:** checks on the size and completeness of each table.
> Typical checks:
> - rows loaded in each table versus the total published by the source (difference as
>   `issue_count`): this also catches parsing problems such as line breaks inside quotes;
> - nulls in the columns the analysis depends on (ids, dates, values, categories).

**What was checked**
- `<check>`
- `<check>`

**Result**

| Check | Issues |
|---|---:|
| `<check_name>` | `<issue_count>` |
| `<check_name>` | `<issue_count>` |

`<What the numbers mean: which problems are real, which are expected (for example nulls
that only appear in a given status), and how big they are compared with the table.>`

**Handling**
- `<problem>`: `<what the project does about it, and where (load script, view, query)>`
- `<problem>`: `<what the project does about it, and where>`

## 02_keys.sql: key integrity

> **How to fill:** checks that the keys of the ER diagram hold.
> Typical checks:
> - primary keys without duplicates;
> - child rows without a parent (orphans) and parents without children;
> - rows that should be unique per key but repeat;
> - lookups without a match (codes without a description, translations missing);
> - joins between datasets that do not match.

**What was checked**
- `<check>`
- `<check>`

**Result**

| Check | Issues |
|---|---:|
| `<check_name>` | `<issue_count>` |
| `<check_name>` | `<issue_count>` |

`<Which keys are sound, which are not, and the likely reason.>`

**Handling**
- `<problem>`: `<what the project does about it, and where>`
- `<problem>`: `<what the project does about it, and where>`

## 03_dates.sql: event order

> **How to fill:** checks that dates follow the order of the process they record.
> Typical checks:
> - an event before the one it depends on (delivered before purchased, answered before
>   created);
> - a status that contradicts its dates (delivered without a delivery date, or the other
>   way around);
> - dates outside the period the dataset covers.

**What was checked**
- `<check>`
- `<check>`

**Result**

| Check | Issues |
|---|---:|
| `<check_name>` | `<issue_count>` |
| `<check_name>` | `<issue_count>` |

`<Which time measures can be trusted and which cannot, and whether the analysis uses
the unreliable ones.>`

**Handling**
- `<problem>`: `<what the project does about it, and where>`
- `<problem>`: `<what the project does about it, and where>`

## Other decisions

> **How to fill:** data choices that are not a check result but change the numbers of
> the analysis: types forced on load, outliers removed, periods cut, rows deduplicated.
> For each one, say what was decided, why, and how much data it affects.

- **`<decision>`:** `<what, why, and how many rows or periods it affects>`
- **`<decision>`:** `<what, why, and how many rows or periods it affects>`
