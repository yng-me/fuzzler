# Import Labels

Replaces the Labels of the Mapping's Datasets with those in the CSV file
at `path`, which has columns `a`, `b` and `match`. `a` and `b` name a
Record of Dataset A and of Dataset B (both of the one Dataset when
deduplicating) by its Source ID, a composite one's parts joined with
`" · "`, or by Record ID when the Dataset has no Source ID. `match` is a
yes (`1`, `true`, `yes`, `y`, `match`, `matched`) or a no (`0`, `false`,
`no`, `n`, `non-match`, `nonmatch`, `no match`, `unmatched`). When a
pair is listed more than once, its last row counts. Labels are used only
by
[`fz_evaluate()`](https://yng-me.github.io/fuzzler/reference/fz_evaluate.md).

## Usage

``` r
fz_import_labels(p, path)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- path:

  A CSV file.

## Value

A list of counts: `labels` (distinct pairs now labelled),
`records_not_found` (rows naming a Record not in the Dataset) and
`invalid_rows` (rows whose flag is unclear, or pairing a Record with
itself).

## Details

A Panel's file also has columns `wave_a` and `wave_b`, naming each
Record's Wave by its Dataset's name or its reference date
(`"YYYY-MM-DD"`); a pair is kept earlier Wave first, and one naming no
Wave, or one Wave twice, is invalid.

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
fz_set_source_id(p, "clinic", "patient_id")
#> $duplicated_values
#> [1] 0
#> 
#> $blank_rows
#> [1] 0
#> 
fz_set_source_id(p, "registry", "registry_ref")
#> $duplicated_values
#> [1] 0
#> 
#> $blank_rows
#> [1] 0
#> 
labels <- tempfile(fileext = ".csv")
writeLines(c("a,b,match", "P-0009,R-107,yes", "P-0011,R-109,yes", "P-0010,R-100,no"), labels)
fz_import_labels(p, labels)
#> $labels
#> [1] 3
#> 
#> $records_not_found
#> [1] 0
#> 
#> $invalid_rows
#> [1] 0
#> 
e <- fz_evaluate(p)
e[c("true_positives", "false_positives", "precision", "recall")]
#> $true_positives
#> [1] 2
#> 
#> $false_positives
#> [1] 1
#> 
#> $precision
#> [1] 0.6666667
#> 
#> $recall
#> [1] 1
#> 
e$false_positive_pairs
#>    a b score  band missed_by_blocking kept
#> 1 10 1    90 match              FALSE TRUE
fz_close_project(p)
```
