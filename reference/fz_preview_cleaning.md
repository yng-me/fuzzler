# Preview Cleaning, and the cleaned Records

`fz_preview_cleaning()` shows what the saved Mapping's Cleaning does to
one Field of one Dataset: the first Records, or with `changed_only` the
first changed ones, with counts over the whole Dataset.
`fz_cleaned_records()` returns the cleaned values the last applied
Cleaning stored.

## Usage

``` r
fz_preview_cleaning(
  p,
  field,
  side = "a",
  changed_only = FALSE,
  n = PREVIEW_RECORDS
)

fz_cleaned_records(p, side = "a", n = Inf)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- field:

  The Field's name.

- side:

  `"a"` or `"b"`: which Dataset of the Mapping. In a Panel, the name or
  id of a Wave's Dataset.

- changed_only:

  Whether to show only Records whose value changed.

- n:

  The most Records to return.

## Value

`fz_preview_cleaning()`: a list with `rows` (a data frame of
`record_id`, `raw`, `cleaned` and any parts), `changed` (Records whose
cleaned value differs from the raw one) and `blanked` (Records with a
raw value Cleaning turned blank). `fz_cleaned_records()`: a data frame
of `record_id`, each Field and each part (`<field>__<part>`).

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
fz_preview_cleaning(p, "dob", side = "a")$rows
#>    record_id        raw    cleaned year month  day
#> 1          1 03/04/1987 1987-04-03 1987    04   03
#> 2          2 1975-11-30 1975-11-30 1975    11   30
#> 3          3 12/09/1990 1990-09-12 1990    09   12
#> 4          4 21/01/1968 1968-01-21 1968    01   21
#> 5          5 05/06/2001 2001-06-05 2001    06   05
#> 6          6 30/12/1955 1955-12-30 1955    12   30
#> 7          7 17/08/1983 1983-08-17 1983    08   17
#> 8          8    unknown       <NA> <NA>  <NA> <NA>
#> 9          9 09/02/1979 1979-02-09 1979    02   09
#> 10        10 03/04/1987 1987-04-03 1987    04   03
#> 11        11 25/07/1994 1994-07-25 1994    07   25
#> 12        12 14/03/1962 1962-03-14 1962    03   14
fz_apply_cleaning(p)
#> Cleaned 12 records (A).
#> Cleaned 10 records (B).
fz_cleaned_records(p, side = "b", n = 3)
#>   record_id clinic_id            name name__given name__middle name__family
#> 1         1     P0001    amira haddad       amira         <NA>       haddad
#> 2         2      <NA> tomasz kowalski      tomasz         <NA>     kowalski
#> 3         3     P0003    grace oneill       grace         <NA>       oneill
#>          dob dob__year dob__month dob__day postcode
#> 1 1987-04-03      1987         04       03   LS14AP
#> 2 1975-11-30      1975         11       30    M12AB
#> 3 1990-09-12      1990         09       12   NW16XE
fz_close_project(p)
```
