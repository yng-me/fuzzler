# Pair details

One of the last run's pairs: both Records as imported, and how each
compared Field scored under the run's settings.

## Usage

``` r
fz_pair_details(p, a, b, dataset_a = NULL, dataset_b = NULL)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- a, b:

  The pair's Record IDs, as
  [`fz_matched_pairs()`](https://yng-me.github.io/fuzzler/reference/fz_matched_pairs.md)
  gives them.

- dataset_a, dataset_b:

  In a Panel, the Waves of `a` and `b`, by name or ID; ignored
  otherwise.

## Value

A list: `a` and `b` (each Record's imported values, a one-row data
frame), `fields` (a data frame of each compared Field's cleaned values,
`level`, `similarity`, `weight`, `points` (its share of a weighted
Score) and `match_weight` (log2(m / u) under probabilistic scoring)),
and the pair's `score`, `match_weight`, `band`, `rules`, `blocks`,
`vetoed`, `verdict`, `decided_at` and `lost_one_to_one`; in a Panel,
`across_gap` too: whether the pair skips a Wave.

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
pair <- fz_matched_pairs(p, n = 1)
details <- fz_pair_details(p, pair$a[1], pair$b[1])
details$fields[, c("field", "a", "b", "level")]
#>       field            a            b level
#> 1 clinic_id        P0001        P0001 exact
#> 2      name amira haddad amira haddad exact
#> 3       dob   1987-04-03   1987-04-03 exact
#> 4  postcode       LS14AP       LS14AP exact
fz_close_project(p)
```
