# Run matching

Finds every pair of Records that a switched-on Exact rule matches,
classifies them, builds the Match groups and stores the result,
replacing the last run's. Cleaning must be applied and up to date first.
Pairs with a Verdict are always kept, so their Verdicts still apply. A
Panel keeps each link between two Waves whose Records and settings have
not changed since the last run (by R or the app), and links only the
rest again.

## Usage

``` r
fz_run_matching(p)

fz_matching_status(p)

fz_matching_summary(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

`fz_run_matching()`: `p`, invisibly. `fz_matching_status()`: one of
`"not_run"`, `"up_to_date"` or `"out_of_date"`. `fz_matching_summary()`:
a list as the app stores it, or `NULL` before any run.

## Details

`fz_matching_status()` says whether the stored result matches the
current rules, settings and Cleaning. `fz_matching_summary()` gives the
last run's key figures.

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
fz_matching_status(p)
#> [1] "up_to_date"
fz_matching_summary(p)$groups
#> [1] 12
fz_close_project(p)
```
