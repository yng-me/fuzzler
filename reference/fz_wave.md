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
