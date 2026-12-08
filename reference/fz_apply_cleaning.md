# Apply Cleaning

Cleans every Field on every side of the Mapping and stores the result,
ready for matching. If it fails or is interrupted, the previously
applied Cleaning stays as it was. `fz_cleaning_status()` says whether
the stored values match the current Mapping, and `fz_field_cleaning()`
says so per Field.

## Usage

``` r
fz_apply_cleaning(p)

fz_cleaning_status(p)

fz_field_cleaning(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

`fz_apply_cleaning()`: `p`, invisibly. `fz_cleaning_status()`: one of
`"not_applied"`, `"up_to_date"` or `"out_of_date"`.
`fz_field_cleaning()`: a data frame of `field` and `status`.
