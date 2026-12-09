# Templates: reuse a setup on new data

`fz_save_template()` writes the Mapping's Fields and Cleaning, the Exact
rules, and the fuzzy and matching settings to a JSON file the Fuzzle app
reads too. It names source columns but holds no Dataset IDs, paths or
data values. A Panel's Fields each keep the columns most of its Waves
read, the earliest Wave's on a tie, as one set for every Wave.

## Usage

``` r
fz_save_template(p, path)

fz_load_template(p, path)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- path:

  The Template file.

## Value

`fz_save_template()`: `p`, invisibly. `fz_load_template()`: a list of
`mapping`, the Mapping as saved, and `missing`, a data frame of the
sources it could not fill: `field`, `side` (`"a"` for every Wave of a
Panel), `wave` (in a Panel, the Wave's Dataset ID) and `columns` (a list
of the Template's columns).

## Details

`fz_load_template()` replaces the Mapping's Fields, the Exact rules and
the settings with a Template's, keeping the chosen Datasets. Each source
column is found in its Dataset ignoring case; a Field whose columns are
not all there is left without a source and listed in `missing`. A
Panel's Template fills both sides of a Link from its one set; any
Template fills each Wave of a Panel from its A columns. A Template
without fuzzy or matching settings leaves the project's own.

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
fz_save_fuzzy_settings(p,
  blocking_rules = list(
    fz_blocking_rule("family name sound", fz_key("name", "family", "soundex")),
    fz_blocking_rule("birth year", fz_key("dob", transform = "year"))
  ),
  hard_rules = list(fz_hard_rule("dob", "year", amount = 1))
)
template <- tempfile(fileext = ".json")
fz_save_template(p, template)

q <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(q, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#> Imported 'clinic': 12 records.
fz_import_csv(q, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#> Imported 'registry': 10 records.
fz_choose_datasets(q, "clinic", "registry")
fz_load_template(q, template)
#> $mapping
#> $mapping$datasets
#> $mapping$datasets$mode
#> [1] "link"
#> 
#> $mapping$datasets$a
#> [1] 1
#> 
#> $mapping$datasets$b
#> [1] 2
#> 
#> 
#> $mapping$fields
#> $mapping$fields[[1]]
#> <fuzzle field> clinic_id (id)
#>   A: patient_id 
#>   B: clinic_id 
#>   cleaning: placeholders, uppercase, lettersAndDigits 
#> 
#> $mapping$fields[[2]]
#> <fuzzle field> name (personName)
#>   A: first_name + last_name 
#>   B: full_name 
#>   cleaning: placeholders, trim, collapseSpaces, lowercase, removeAccents, commaNameOrder, punctuation, removeWords, removeTrailingWords 
#> 
#> $mapping$fields[[3]]
#> <fuzzle field> dob (date)
#>   A: date_of_birth 
#>   B: birth_date 
#>   cleaning: placeholders, trim, readDate 
#> 
#> $mapping$fields[[4]]
#> <fuzzle field> postcode (postcode)
#>   A: postcode 
#>   B: post_code 
#>   cleaning: placeholders, uppercase, lettersAndDigits 
#> 
#> 
#> 
#> $missing
#> [1] field   side    wave    columns
#> <0 rows> (or 0-length row.names)
#> 
fz_close_project(q)
fz_close_project(p)
```
