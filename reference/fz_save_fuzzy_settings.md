# Fuzzy matching settings

`fz_save_fuzzy_settings()` replaces how Candidate pairs are found and
scored. Pairs scoring at least `upper_threshold` are a Match, below
`lower_threshold` a Non-match, and between the two Review. Pairs scoring
below `keep_from` are counted but not kept, so thresholds can move down
to it later without running again. A Field given no comparison is
compared with its type's defaults. `fz_fuzzy_settings()` returns the
saved settings, with a comparison for every Field in the Mapping's
order.

## Usage

``` r
fz_save_fuzzy_settings(
  p,
  blocking_rules,
  comparisons = list(),
  hard_rules = list(),
  upper_threshold = 85,
  lower_threshold = 60,
  keep_from = 40,
  one_to_one = FALSE,
  scoring = "weighted"
)

fz_fuzzy_settings(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- blocking_rules:

  A list of rules from
  [`fz_blocking_rule()`](https://yng-me.github.io/fuzzler/reference/fz_blocking_rule.md).

- comparisons:

  A list from
  [`fz_comparison()`](https://yng-me.github.io/fuzzler/reference/fz_comparison.md).

- hard_rules:

  A list from
  [`fz_hard_rule()`](https://yng-me.github.io/fuzzler/reference/fz_hard_rule.md).

- upper_threshold, lower_threshold, keep_from:

  Scores from 0 to 100.

- one_to_one:

  When linking, let each Record keep only its best-scoring Match.

- scoring:

  `"weighted"` (each Field's weight times the credit its level earns) or
  `"probabilistic"`.

## Value

`fz_save_fuzzy_settings()`: `p`, invisibly. `fz_fuzzy_settings()`: the
settings as a list in the app's shape, or `NULL`.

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
fz_fuzzy_settings(p)$upperThreshold
#> [1] 85
fz_close_project(p)
```
