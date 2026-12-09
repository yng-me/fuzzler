# Panels: follow the same people through Waves

A Panel links two or more Datasets, its Waves, each collected on a
reference date: each Wave is linked one-to-one with the one before, then
Records still unlinked are tried against earlier Waves, nearest first.
Every Panel member gets a Panel ID that later runs keep.

## Usage

``` r
fz_wave(
  dataset,
  date,
  sources = list(),
  panel_id_column = NULL,
  household_column = NULL
)

fz_choose_waves(p, waves)

fz_convert_to_panel(p, date_a, date_b)
```

## Arguments

- dataset:

  The Wave's Dataset, by name or ID.

- date:

  Its reference date, as a `Date` or `"YYYY-MM-DD"`.

- sources:

  The columns it gives each Field, as a named list of character vectors;
  a Field it leaves out takes the Field's own columns (`a` in
  [`fz_field()`](https://yng-me.github.io/fuzzler/reference/fz_field.md))
  when the Dataset has them all.

- panel_id_column:

  A column of Panel IDs from an earlier system, to keep; `NULL` for
  none.

- household_column:

  A column whose shared values group the Wave's Records into Households
  (see
  [`fz_household_ids()`](https://yng-me.github.io/fuzzler/reference/fz_wave_households.md));
  `NULL` for none.

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- waves:

  A list of Waves from `fz_wave()`.

- date_a, date_b:

  The reference dates of Datasets A and B.

## Value

`fz_wave()`: a list. The others: `p`, invisibly.

## Details

`fz_wave()` describes one Wave. `fz_choose_waves()` makes the Mapping a
Panel of `waves`. `fz_convert_to_panel()` makes a Link project a Panel
of its two Datasets, each side's columns becoming its Wave's; Verdicts,
Decisions and Labels are kept, turned round when B is the earlier Wave.
Once a Panel has run there is no going back to deduplicating or linking.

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
fz_wave("clinic", "2024-01-01", panel_id_column = "patient_id")
#> $dataset
#> [1] "clinic"
#> 
#> $referenceDate
#> [1] "2024-01-01"
#> 
#> $sources
#> list()
#> 
#> $panelIdColumn
#> [1] "patient_id"
#> 

fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
waves <- fz_mapping(p)$datasets$waves
waves[[1]]$panelIdColumn <- "patient_id"
fz_choose_waves(p, waves)
fz_close_project(p)
```
