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
