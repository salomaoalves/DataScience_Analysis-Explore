# ER diagram: `<dataset name>`

> **Template.** Copy this file to `docs/er_diagram.md` and replace every `<...>`.
> The lines starting with `>` explain how to fill each part: delete them when done.
> A diagram is written by hand: the tables and types can be read from the database, but
> the keys, relationships and pitfalls come from the dataset documentation and from
> checking the data.

> **How to fill:** say where the column names and types come from and how they were
> confirmed. Mention any quirk of the source that is kept on purpose (typos in column
> names, columns renamed on load).

Columns and types confirmed with `<command or query>` on `<source files>`.

`<number>` tables, with the table names used in `<load script>`. `<quirks kept from the
source, if any>`.

## Diagram

> **How to fill:**
> 1. List the tables and their columns and types. After loading the data, this query
>    returns them in DuckDB:
>    ```sql
>    SELECT c.table_name, c.column_name, c.data_type
>    FROM information_schema.columns AS c
>    INNER JOIN information_schema.tables AS t
>        ON c.table_name = t.table_name AND c.table_schema = t.table_schema
>    WHERE t.table_schema = 'main' AND t.table_type = 'BASE TABLE'  -- tables, not views
>    ORDER BY c.table_name, c.ordinal_position;
>    ```
>    Use the types of the final tables (after any type conversion script), not the raw
>    CSV types.
> 2. Mark the keys after each type: `PK` (primary key), `FK` (foreign key), or `PK, FK`.
>    A CSV declares no keys: take them from the dataset documentation and confirm each
>    one with a data quality check (unique values for a PK, no orphans for an FK).
> 3. Write one relationship line per link: `<table_a> <cardinality> <table_b> : "<verb>"`.
>    Pick the cardinality the **data** shows, not the one the documentation promises:
>    if a "1:1" link has duplicates, draw it as `||--o{`.
> 4. Add a short note in quotes after a column when it hides a trap
>    (`"may repeat"`, `"several rows per key"`, `"kept as VARCHAR"`).
> 5. In the example below, replace `table_a`, `type`, `column_1`, `verb` and `note`.
>    Keep the names free of `<`, `>` and spaces, or the diagram will not render.
>
> Cardinality symbols, one on each side of `--`:
>
> | Symbol | Meaning |
> |---|---|
> | `\|\|` | exactly one |
> | `o\|` | zero or one |
> | `\|{` | one or more |
> | `o{` | zero or more |

```mermaid
erDiagram
    table_a ||--o{ table_b : "verb"
    table_b }o--|| table_c : "verb"

    table_a {
        type column_1 PK
        type column_2 "note"
    }
    table_b {
        type column_1 PK
        type column_2 FK
    }
    table_c {
        type column_1 PK
    }
```

## Cardinalities and pitfalls

> **How to fill:** one row per relationship of the diagram. Say the cardinality in words
> and what breaks if it is ignored: duplicated values after a join, rows lost in an inner
> join, a key that is not what its name suggests. Point to the check or view that
> confirms or handles it (for example `sql/quality/02_keys.sql` or a `vw_*` view).

| Link | Note |
|---|---|
| `<table_a>.<column>` ↔ `<table_b>.<column>` | `<cardinality>`. `<what to watch for and how the project handles it>` |
| `<table_b>` ↔ `<table_c>` | `<cardinality>`. `<what to watch for and how the project handles it>` |

## Keeping it up to date

> **How to fill:** keep this checklist, and run through it whenever the data or the load
> scripts change.

- [ ] Every table and column of the database is in the diagram, with the current type.
- [ ] Every `PK` and `FK` is backed by a data quality check.
- [ ] Every cardinality matches what the checks found.
- [ ] Every pitfall in the table points to the check or view that handles it.
