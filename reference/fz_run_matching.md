# Run matching

Finds every pair of Records that a switched-on Exact rule matches,
classifies them, builds the Match groups and stores the result,
replacing the last run's. Cleaning must be applied and up to date first.
Pairs with a Verdict are always kept, so their Verdicts still apply. A
Panel keeps each link between two Waves whose Records and settings have
not changed since the last run (by R or the app), and links only the
rest again.

## Usage

``` r
fz_run_matching(p)

fz_matching_status(p)

fz_matching_summary(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

`fz_run_matching()`: `p`, invisibly. `fz_matching_status()`: one of
`"not_run"`, `"up_to_date"` or `"out_of_date"`. `fz_matching_summary()`:
a list as the app stores it, or `NULL` before any run.

## Details

`fz_matching_status()` says whether the stored result matches the
current rules, settings and Cleaning. `fz_matching_summary()` gives the
last run's key figures.
