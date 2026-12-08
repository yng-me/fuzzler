# Matched pairs

The last run's pairs that joined a Match group, in Record ID order, with
every Exact rule that held.

## Usage

``` r
fz_matched_pairs(p, n = Inf)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- n:

  The most Records to return.

## Value

A data frame of `a` and `b` (Record IDs in Dataset A and B; the lower
and higher when deduplicating) and `rules`, a list column.
