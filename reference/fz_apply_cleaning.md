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
fz_apply_cleaning(p)
#> Cleaned 12 records (A).
#> Cleaned 10 records (B).
fz_cleaning_status(p)
#> [1] "up_to_date"
fz_field_cleaning(p)
#>       field     status
#> 1 clinic_id up_to_date
#> 2      name up_to_date
#> 3       dob up_to_date
#> 4  postcode up_to_date
fz_close_project(p)
```
