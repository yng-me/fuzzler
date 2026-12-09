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

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_choose_datasets(p, "clinic", "registry")
fz_save_mapping(p, list(
  fz_field("clinic_id", "id", a = "patient_id", b = "clinic_id"),
  fz_field("name", "person_name", a = c("first_name", "last_name"), b = "full_name"),
  fz_field("dob", "date", a = "date_of_birth", b = "birth_date"),
  fz_field("postcode", "postcode", a = "postcode", b = "post_code")
))
fz_apply_cleaning(p)
#> Cleaned 12 records (A).
#> Cleaned 10 records (B).
fz_save_fuzzy_settings(p,
  blocking_rules = list(
    fz_blocking_rule("family name sound", fz_key("name", "family", "soundex")),
    fz_blocking_rule("birth year", fz_key("dob", transform = "year"))
  ),
  hard_rules = list(fz_hard_rule("dob", "year", amount = 1))
)
fz_run_matching(p)
#> Blocking rule 'family name sound': 9 Candidate pairs.
#> Blocking rule 'birth year': 10 Candidate pairs.
#> Matching found 9 Match groups of two or more, holding 19 records.
head(fz_results(p, "long"))
#>   group_id  dataset record_id match_status lowest_score clinic_id
#> 1        1   clinic         1      matched           90    P-0001
#> 2        1   clinic        10      matched           90    P-0010
#> 3        1 registry         1      matched           90    P-0001
#> 4        2   clinic         2      matched          100    P-0002
#> 5        2 registry         2      matched          100      <NA>
#> 6        3   clinic         3      matched          100    P-0003
#>              name         dob postcode
#> 1    Amira Haddad  03/04/1987  LS1 4AP
#> 2     Amira Hadad  03/04/1987  LS1 4AP
#> 3   Haddad, Amira  1987-04-03   ls14ap
#> 4 Tomasz Kowalski  1975-11-30   M1 2AB
#> 5 Tomasz Kowalski 30 Nov 1975   M1 2AB
#> 6   Grace O'Neill  12/09/1990  NW1 6XE
folder <- tempfile()
dir.create(folder)
fz_export(p, folder, tables = c("summary", "pairs"))
#> Writing summary.
#> Writing pairs.
list.files(folder)
#> [1] "pairs.csv"             "pairs.manifest.json"   "summary.csv"          
#> [4] "summary.manifest.json"
fz_close_project(p)
```
