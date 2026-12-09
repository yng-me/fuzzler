# Set a Dataset's Source ID

The Source ID is the column, or columns in order, that identify a Record
in its source system. Exports carry it, and
[`fz_import_labels()`](https://yng-me.github.io/fuzzler/reference/fz_import_labels.md)
names Records by it. Columns with duplicated or blank values are still
accepted; the counts returned say what is wrong.

## Usage

``` r
fz_set_source_id(p, dataset, columns)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- dataset:

  A Dataset's name or ID.

- columns:

  Column names, in order;
  [`character()`](https://rdrr.io/r/base/character.html) clears the
  Source ID.

## Value

A list of counts: `duplicated_values` (distinct values on more than one
Record) and `blank_rows` (Records with a part missing or blank).

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_set_source_id(p, "clinic", "patient_id")
#> $duplicated_values
#> [1] 0
#> 
#> $blank_rows
#> [1] 0
#> 
fz_close_project(p)
```
