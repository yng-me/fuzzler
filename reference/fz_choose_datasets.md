# Choose the Datasets to match, and the Mapping

`fz_choose_datasets()` points the Mapping at one Dataset to deduplicate,
or two to link. Fields keep their names, types and Cleaning; a Field's
source is cleared unless the new Dataset has all of its columns.
`fz_save_mapping()` replaces the Mapping's Fields; Exact rules lose
terms whose Field has gone. `fz_mapping()` returns the saved Mapping.

## Usage

``` r
fz_choose_datasets(p, a, b = NULL)

fz_save_mapping(p, fields)

fz_mapping(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- a:

  The Dataset to deduplicate, or Dataset A to link, by name or ID.

- b:

  Dataset B to link, by name or ID; `NULL` to deduplicate `a`.

- fields:

  A list of Fields from
  [`fz_field()`](https://yng-me.github.io/fuzzler/reference/fz_field.md).

## Value

`fz_mapping()`: a list with `datasets` (its `mode`, and the Dataset IDs)
and `fields`, or `NULL` before any is saved. The others: `p`, invisibly.
