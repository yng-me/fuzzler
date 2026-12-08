# Define a Field

A Field is a named variable used for matching, such as date of birth,
with a Field type that decides its default Cleaning and comparison. Each
Dataset supplies at most one source for it: one column, or several
joined in order with a space.

## Usage

``` r
fz_field(
  name,
  type,
  a = character(),
  b = character(),
  cleaning = fz_default_cleaning(type)
)
```

## Arguments

- name:

  The Field's name, unique in the Mapping ignoring case.

- type:

  The Field type: one of `"person_name"`, `"given_name"`,
  `"family_name"`, `"organisation_name"`, `"date"`, `"address"`,
  `"postcode"`, `"coordinates"`, `"area_code"`, `"age"`, `"id"`,
  `"phone"`, `"email"`, `"free_text"` or `"categorical"` (or the app's
  camelCase).

- a:

  Columns of Dataset A (the deduplicated Dataset) that make it.

- b:

  Columns of Dataset B that make it; empty when deduplicating.

- cleaning:

  A list of Cleaning steps, run in order; by default the type's own (see
  [`fz_default_cleaning()`](https://yng-me.github.io/fuzzler/reference/fz_default_cleaning.md)).

## Value

A `fuzzle_field`.

## Examples

``` r
fz_field("dob", "date", a = "birth_date", b = "dob")
#> <fuzzle field> dob (date)
#>   A: birth_date 
#>   B: dob 
#>   cleaning: placeholders, trim, readDate 
fz_field("name", "person_name", a = c("given", "family"),
  cleaning = list(fz_step_trim(), fz_step_lowercase()))
#> <fuzzle field> name (personName)
#>   A: given + family 
#>   B: - 
#>   cleaning: trim, lowercase 
```
