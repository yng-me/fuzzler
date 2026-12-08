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
