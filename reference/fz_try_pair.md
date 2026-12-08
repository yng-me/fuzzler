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
