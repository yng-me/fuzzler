# Datasets and their Records

`fz_datasets()` lists the Project's Datasets in import order.
`fz_records()` returns a Dataset's Records in Record ID order; with
`search`, only those holding it in any column (ignoring case) or having
it as their Record ID.

## Usage

``` r
fz_datasets(p)

fz_records(p, dataset, search = NULL, n = Inf)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- dataset:

  A Dataset's name or ID.

- search:

  Text to look for; `NULL` returns every Record.

- n:

  The most Records to return.

## Value

A data frame. `fz_datasets()` has one row per Dataset, with its `kind`
of source and list columns `columns` and `source_id_columns`.
`fz_records()` has `record_id` and then the Dataset's columns.

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_datasets(p)[, c("id", "name", "row_count")]
#>   id     name row_count
#> 1  1   clinic        12
#> 2  2 registry        10
fz_records(p, "clinic", search = "amira")
#>   record_id patient_id first_name last_name date_of_birth postcode
#> 1         1     P-0001      Amira    Haddad    03/04/1987  LS1 4AP
#> 2        10     P-0010      Amira     Hadad    03/04/1987  LS1 4AP
#>                      email
#> 1 amira.haddad@example.org
#> 2                     <NA>
fz_close_project(p)
```
