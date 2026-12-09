# Move the Band thresholds after a run

`fz_band_counts()` counts how many of the last run's pairs each Band
would hold at other thresholds, without changing anything; one-to-one
linking is not applied, so Matches may be slightly over.
`fz_apply_thresholds()` re-bands the pairs at the new thresholds,
re-applies one-to-one linking, rebuilds the Match groups and saves the
thresholds to the fuzzy settings, so the results stay up to date.
Neither scores pairs again, so `lower` cannot go below the score pairs
were kept from.

## Usage

``` r
fz_band_counts(p, upper, lower)

fz_apply_thresholds(p, upper, lower)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- upper, lower:

  Scores from 0 to 100: Match from `upper`, Review from `lower`.

## Value

`fz_band_counts()`: a list of `matched`, `review` and `nonMatch`.
`fz_apply_thresholds()`: `p`, invisibly.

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
fz_band_counts(p, upper = 90, lower = 60)
#> $matched
#> [1] 10
#> 
#> $review
#> [1] 0
#> 
#> $nonMatch
#> [1] 0
#> 
fz_apply_thresholds(p, upper = 90, lower = 60)
fz_close_project(p)
```
