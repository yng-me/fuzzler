# Evaluate matching against Labels

Measures the last fuzzy run's Bands, as if its thresholds were `upper`
and `lower`, against the Labels from
[`fz_import_labels()`](https://yng-me.github.io/fuzzler/reference/fz_import_labels.md)
and the pairs judged Matched or Unmatched. Where a Verdict and a Label
disagree, the Label wins. Verdicts are not predictions: a pair is
predicted by its Band alone. A labelled match that blocking never paired
is a false negative.

## Usage

``` r
fz_evaluate(p, upper = NULL, lower = NULL)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- upper, lower:

  Thresholds to evaluate at; by default the last run's.

## Value

A list: `labels` (counts `imported`, `verdicts` and `conflicts`),
`true_positives`, `false_positives`, `false_negatives`,
`true_negatives`, `in_review`, `missed_by_blocking`, `precision`,
`recall` and `f1` (`NA` when undefined), `curve` (precision and recall
at each Match threshold from 0 to 100), and up to 50 sample
`false_positive_pairs` (highest Score first) and `false_negative_pairs`
(lowest first).

In a Panel, a Label between Waves the run never compared directly is
judged by whether both Records share a Panel ID, and is left out of the
curve; the samples name each pair's Datasets; and `wave_pairs` gives the
figures per pair of Waves, nearest first, then those judged by Panel ID
(with no Datasets).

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
# a stricter upper threshold sends the 90-point false positive to review
e <- fz_evaluate(p, upper = 95, lower = 60)
e[c("true_positives", "false_positives", "precision", "recall")]
#> $true_positives
#> [1] 2
#> 
#> $false_positives
#> [1] 0
#> 
#> $precision
#> [1] 1
#> 
#> $recall
#> [1] 1
#> 
fz_close_project(p)
```
