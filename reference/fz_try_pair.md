# Try a pair

Scores Record `a` of Dataset A against Record `b` of Dataset B (both of
the one Dataset when deduplicating) under fuzzy `settings`, which need
not be saved: to see what a change to the comparisons, weights,
thresholds or hard rules would do before running. Needs Cleaning
applied, not a run. Exact rules are not tried.

## Usage

``` r
fz_try_pair(p, a, b, settings = fz_fuzzy_settings(p))
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- a, b:

  Record IDs.

- settings:

  Fuzzy settings, as
  [`fz_fuzzy_settings()`](https://yng-me.github.io/fuzzler/reference/fz_save_fuzzy_settings.md)
  returns them; by default the saved ones.

## Value

A list: `fields` (as in
[`fz_pair_details()`](https://yng-me.github.io/fuzzler/reference/fz_pair_details.md)),
`score` (0-100, `NA` when no Field could be compared), `match_weight`
(under probabilistic scoring), `band` (from the Score and hard rules)
and `vetoed`.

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
trial <- fz_try_pair(p, 1, 1)
trial$fields[, c("field", "a", "b", "level")]
#>       field            a            b level
#> 1 clinic_id        P0001        P0001 exact
#> 2      name amira haddad amira haddad exact
#> 3       dob   1987-04-03   1987-04-03 exact
#> 4  postcode       LS14AP       LS14AP exact
trial[c("score", "band")]
#> $score
#> [1] 100
#> 
#> $band
#> [1] "match"
#> 
fz_close_project(p)
```
