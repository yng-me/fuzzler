# Import a data frame

Copies a data frame into the Project as a new Dataset, through a
temporary Parquet file, so it is kept as a Parquet import is: columns
keep their types (factors become text), and Records are numbered from 1
in row order.

## Usage

``` r
fz_import_data_frame(p, data, name, columns = NULL)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- data:

  A data frame.

- name:

  The new Dataset's name.

- columns:

  Column names to keep, in any order; `NULL` keeps them all.

## Value

`p`, invisibly.

## Examples

``` r
p <- fz_create_project(tempfile())
fz_import_data_frame(p, data.frame(id = 1:2, name = c("Ada", "Alan")), "people")
#> Imported 'people': 2 records.
fz_records(p, "people")
#>   record_id id name
#> 1         1  1  Ada
#> 2         2  2 Alan
fz_close_project(p)
```
