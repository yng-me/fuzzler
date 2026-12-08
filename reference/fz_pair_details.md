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
