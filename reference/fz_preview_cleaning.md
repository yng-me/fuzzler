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
