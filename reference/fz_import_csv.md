# Import a CSV or TSV file

Copies a delimited text file into the Project as a new Dataset. Every
column is read as text, and Records are numbered from 1 in file order.
The delimiter, header and encoding are detected unless given.
`fz_preview_csv()` shows how the file would be read, without importing
it.

## Usage

``` r
fz_import_csv(
  p,
  path,
  name = NULL,
  delimiter = NULL,
  header = NULL,
  encoding = NULL,
  columns = NULL
)

fz_preview_csv(p, path, delimiter = NULL, header = NULL, encoding = NULL)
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

- delimiter, header, encoding:

  How to read the file; `NULL` detects it. `encoding` is one of
  `"utf-8"`, `"utf-16"` or `"latin-1"`.

- columns:

  Column names to keep, in any order; `NULL` keeps them all.

## Value

`fz_import_csv()`: `p`, invisibly. `fz_preview_csv()`: a list with the
suggested `name`, the `format` it would be read with, and its first 100
`rows` as a data frame.

## Examples

``` r
csv <- tempfile(fileext = ".csv")
writeLines(c("id,name", "1,Ada", "2,Alan"), csv)
p <- fz_create_project(tempfile())
fz_preview_csv(p, csv)$format
#> $delimiter
#> [1] ","
#> 
#> $hasHeader
#> [1] TRUE
#> 
#> $encoding
#> [1] "utf-8"
#> 
fz_import_csv(p, csv, name = "people")
#> Imported 'people': 2 records.
fz_records(p, "people")
#>   record_id id name
#> 1         1  1  Ada
#> 2         2  2 Alan
fz_close_project(p)
```
