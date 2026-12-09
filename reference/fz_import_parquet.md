# Import a Parquet file

Copies a Parquet file into the Project as a new Dataset. Columns keep
their Parquet types, and Records are numbered from 1 in file order.

## Usage

``` r
fz_import_parquet(p, path, name = NULL, columns = NULL, key = NULL)

fz_preview_parquet(p, path, key = NULL)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- path:

  Path to the file.

- name:

  The new Dataset's name; by default the file's name, or the next free
  `<name>_<n>` when that is taken. Names are compared ignoring case.

- columns:

  Column names to keep, in any order; `NULL` keeps them all.

- key:

  The key an encrypted file was written with (16, 24 or 32 bytes, or
  base64 of those); ignored for a plain file.

## Value

`fz_import_parquet()`: `p`, invisibly. `fz_preview_parquet()`: a list
with the suggested `name` and the first 100 `rows`.

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
parquet <- tempfile(fileext = ".parquet")
DBI::dbExecute(p$con, sprintf(
  "COPY (SELECT 1 AS id, 'Ada' AS name) TO '%s' (FORMAT parquet)", parquet))
#> [1] 1
fz_preview_parquet(p, parquet)$rows
#>   id name
#> 1  1  Ada
fz_import_parquet(p, parquet, name = "people")
#> Imported 'people': 1 records.
fz_records(p, "people")
#>   record_id id name
#> 1         1  1  Ada
fz_close_project(p)
```
