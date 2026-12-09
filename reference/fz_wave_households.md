# Households

A Wave's Household column (set with
[`fz_wave()`](https://yng-me.github.io/fuzzler/reference/fz_wave.md))
groups its Records into Households; a blank value is a Household of one,
and values are compared trimmed. A Panel run follows each Household to
later Waves through the Panel members it shares with them, and gives it
a Household ID (`H000001` and on) it keeps across runs.
`fz_wave_households()` counts each Wave's Households from the saved
Mapping, `fz_household_ids()` gives every Record its Household ID from
the last run, and `fz_household_events()` lists what happened to each
Household: `"new"`, `"split"` (first seen with members of `other`, which
another Household carried on), `"merged"` (its members went into
`other`) and `"ended"`.

## Usage

``` r
fz_wave_households(p)

fz_household_ids(p)

fz_household_events(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

Data frames. `fz_wave_households()`: `dataset`, `households`, `records`
and `alone` (Households of one) for each Wave with a Household column,
in date order. `fz_household_ids()`: `dataset`, `record_id`,
`household_id` and `source_value` (the Household column's value), Wave
by Wave. `fz_household_events()`: `household_id`, `dataset`, `kind` and
`other`, in order.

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
fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
waves <- fz_mapping(p)$datasets$waves
waves[[1]]$householdColumn <- "postcode"
waves[[2]]$householdColumn <- "post_code"
fz_choose_waves(p, waves)
fz_wave_households(p)
#>   dataset households records alone
#> 1       1         11      12    10
#> 2       2         10      10    10
fz_apply_cleaning(p)
#> Cleaned 12 records (Wave 1).
#> Cleaned 10 records (Wave 2).
fz_run_matching(p)
#> Blocking rule 'family name sound' (Waves 1–2): 9 Candidate pairs.
#> Blocking rule 'birth year' (Waves 1–2): 10 Candidate pairs.
#> Matching found 9 Match groups of two or more, holding 18 records.
head(fz_household_ids(p))
#>   dataset record_id household_id source_value
#> 1       1         1      H000001      LS1 4AP
#> 2       1         2      H000002       M1 2AB
#> 3       1         3      H000003      NW1 6XE
#> 4       1         4      H000004       B5 7RT
#> 5       1         5      H000005      EH1 1YZ
#> 6       1         6      H000006      BT1 5GS
head(fz_household_events(p))
#>   household_id dataset kind other
#> 1      H000001       1  new  <NA>
#> 2      H000002       1  new  <NA>
#> 3      H000003       1  new  <NA>
#> 4      H000004       1  new  <NA>
#> 5      H000005       1  new  <NA>
#> 6      H000006       1  new  <NA>
fz_close_project(p)
```
