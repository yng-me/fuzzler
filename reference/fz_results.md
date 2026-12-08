# Export matching results

The last run's results, as the app exports them:

- `summary`: one row of the run's and review's figures.

- `long`: a row per Record, with its Match group, its match status
  (`"matched"`, `"review"` or `"unmatched"`), the group's lowest Score,
  its Source ID and its Fields as imported.

- `wide`: a row per linked pair, both Records' source columns side by
  side, prefixed `a_` and `b_`.

- `pairs`: a row per kept pair, Review ones included, with its Verdict
  and each compared Field's level.

- `decisions`: every Verdict change, oldest first.

## Usage

``` r
fz_results(p, table)

fz_export(
  p,
  folder,
  tables = EXPORT_DEFAULT,
  format = c("csv", "tsv", "parquet"),
  replace = FALSE,
  protect_formulas = FALSE
)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- table, tables:

  Which of `"summary"`, `"long"`, `"wide"`, `"pairs"`, `"decisions"`,
  and for a Panel `"id_changes"` and `"household_events"`.

- folder:

  An existing folder to write into.

- format:

  `"csv"`, `"tsv"` or `"parquet"`.

- replace:

  Replace files already there.

- protect_formulas:

  For CSV and TSV, start with `'` each text value a spreadsheet would
  run as a formula.

## Value

`fz_results()`: a data frame. `fz_export()`: the paths written,
invisibly.

## Details

A Panel's tables differ: `long` names each Record by Panel ID and Wave,
its status `"followed"`, `"review"` or `"single"`; `wide` has a row per
Panel member with each Wave's Record beside the others, prefixed `w1_`,
`w2_` and on; `pairs` and `decisions` name the Dataset and Wave of both
ends. Two tables are a Panel's only: `id_changes`, every change of a
Record's Panel ID, and `household_events`.

`fz_results()` returns one table as a data frame. `fz_export()` writes
tables to `folder` as `<table>.<format>`, each with a
`<table>.manifest.json` recording what it was made from: settings and
input file hashes, never data values.
