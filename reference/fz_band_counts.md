# Move the Band thresholds after a run

`fz_band_counts()` counts how many of the last run's pairs each Band
would hold at other thresholds, without changing anything; one-to-one
linking is not applied, so Matches may be slightly over.
`fz_apply_thresholds()` re-bands the pairs at the new thresholds,
re-applies one-to-one linking, rebuilds the Match groups and saves the
thresholds to the fuzzy settings, so the results stay up to date.
Neither scores pairs again, so `lower` cannot go below the score pairs
were kept from.

## Usage

``` r
fz_band_counts(p, upper, lower)

fz_apply_thresholds(p, upper, lower)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- upper, lower:

  Scores from 0 to 100: Match from `upper`, Review from `lower`.

## Value

`fz_band_counts()`: a list of `matched`, `review` and `nonMatch`.
`fz_apply_thresholds()`: `p`, invisibly.
