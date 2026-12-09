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

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_choose_datasets(p, "clinic", "registry")
fz_save_mapping(p, list(
  fz_field("clinic_id", "id", a = "patient_id", b = "clinic_id"),
  fz_field("name", "person_name", a = c("first_name", "last_name"), b = "full_name"),
  fz_field("dob", "date", a = "date_of_birth", b = "birth_date"),
  fz_field("postcode", "postcode", a = "postcode", b = "post_code")
))
fz_mapping(p)$datasets
#> $mode
#> [1] "link"
#> 
#> $a
#> [1] 1
#> 
#> $b
#> [1] 2
#> 
fz_close_project(p)
```
