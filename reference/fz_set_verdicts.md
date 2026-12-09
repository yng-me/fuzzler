# Review pairs

After
[`fz_run_matching()`](https://yng-me.github.io/fuzzler/reference/fz_run_matching.md),
pairs whose Score falls between the thresholds are in Band Review.
`fz_review_pairs()` lists those still without a Verdict.
`fz_set_verdicts()` judges pairs Matched, Unmatched or Uncertain (or
clears their Verdict) as one action, recorded in the Decisions that
`fz_decisions()` lists and `fz_undo()` reverts. Verdicts are kept across
runs. `fz_update_groups()` rebuilds the Match groups from the current
Verdicts without matching again; `fz_review_status()` counts what is
left to review and how many Verdicts the groups do not follow yet.

## Usage

``` r
fz_set_verdicts(p, a, b, verdict, dataset_a = NULL, dataset_b = NULL)

fz_undo(p, action = NULL)

fz_review_pairs(p, n = Inf)

fz_decisions(p, n = Inf)

fz_review_status(p)

fz_update_groups(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- a, b:

  Record IDs of the pairs, as
  [`fz_matched_pairs()`](https://yng-me.github.io/fuzzler/reference/fz_matched_pairs.md)
  gives them.

- verdict:

  `"matched"`, `"unmatched"`, `"uncertain"`, or `NULL` to clear.

- dataset_a, dataset_b:

  In a Panel, the Waves of `a` and `b`: their Datasets by name or ID,
  recycled; ignored otherwise.

- action:

  The action to undo, from `fz_decisions()`; by default the latest that
  is not an undo and was not undone.

- n:

  The most Records to return.

## Value

`fz_set_verdicts()` and `fz_undo()`: how many pairs changed.
`fz_review_pairs()`: a data frame of `a`, `b`, `score` and `rules`; in a
Panel, `dataset_a` and `dataset_b` first. `fz_decisions()`: a data
frame, newest first; in a Panel, with each pair's `dataset_a` and
`dataset_b`. `fz_review_status()`: a list of counts.
`fz_update_groups()`: `p`, invisibly.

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
fz_set_verdicts(p, a = pair$a[1], b = pair$b[1], verdict = "matched")
#> [1] 1
fz_review_status(p)
#> $to_review
#> [1] 0
#> 
#> $uncertain
#> [1] 0
#> 
#> $matched
#> [1] 1
#> 
#> $unmatched
#> [1] 0
#> 
#> $pending
#> [1] 1
#> 
fz_decisions(p)
#>   action a b previous verdict           decided_at undoes
#> 1      1 1 1     <NA> matched 2026-12-09T06:00:53Z     NA
fz_undo(p)
#> [1] 1
fz_review_pairs(p, n = 3)
#> [1] a     b     score rules
#> <0 rows> (or 0-length row.names)
fz_update_groups(p)
fz_close_project(p)
```
