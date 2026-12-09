# Column profiles

Summarises each column of a Dataset's values to guide matching setup,
and saves the result, which
[`fz_suggest_fields()`](https://yng-me.github.io/fuzzler/reference/fz_suggest_fields.md)
reads. Blank values (missing or only whitespace) are counted but left
out of every other figure.

## Usage

``` r
fz_profile(p, dataset)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- dataset:

  A Dataset's name or ID.

## Value

A data frame with a row per column: `name`, `row_count`, `blank_count`,
`approx_distinct`, `min_length`, `max_length`, `value_kind`
(`"integer"`, `"decimal"`, `"date"`, `"email"` or `"text"`, the kind 95%
of filled values fit), `samples` (a list of the first distinct values in
Record order) and `top_values` (a list of data frames of the most common
`value`s and their `count`).

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_profile(p, "clinic")[, c("name", "blank_count", "value_kind")]
#>            name blank_count value_kind
#> 1    patient_id           0       text
#> 2    first_name           0       text
#> 3     last_name           0       text
#> 4 date_of_birth           0       text
#> 5      postcode           0       text
#> 6         email           4      email
fz_close_project(p)
```
