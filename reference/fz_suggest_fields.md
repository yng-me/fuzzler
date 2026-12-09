# Suggest Fields

Drafts Fields for matching Dataset `a` with itself, or with `b`, for you
to check and pass to
[`fz_save_mapping()`](https://yng-me.github.io/fuzzler/reference/fz_choose_datasets.md);
nothing is saved. Columns are named and typed by what their names mean
(`First Name`, `forename` and `fname` all suggest `given_name`), else by
their saved profile (see
[`fz_profile()`](https://yng-me.github.io/fuzzler/reference/fz_profile.md)):
emails, dates, and integers nearly all distinct as IDs; else as free
text. Deduplicating, every column but the Source ID gets a Field.
Linking, columns pair up by meaning, then by nearly identical names, and
a column with no partner gets none. For a Panel, suggest from its first
Wave.

## Usage

``` r
fz_suggest_fields(p, a, b = NULL)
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

## Value

A list of `fuzzle_field`s, each with the type's default Cleaning.

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_suggest_fields(p, "clinic", "registry")
#> [[1]]
#> <fuzzle field> date_of_birth (date)
#>   A: date_of_birth 
#>   B: birth_date 
#>   cleaning: placeholders, trim, readDate 
#> 
#> [[2]]
#> <fuzzle field> postcode (postcode)
#>   A: postcode 
#>   B: post_code 
#>   cleaning: placeholders, uppercase, lettersAndDigits 
#> 
fz_close_project(p)
```
