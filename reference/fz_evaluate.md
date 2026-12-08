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
