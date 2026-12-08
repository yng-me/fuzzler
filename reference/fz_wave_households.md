# Households

A Wave's Household column (set with
[`fz_wave()`](https://yng-me.github.io/fuzzler/reference/fz_wave.md))
groups its Records into Households; a blank value is a Household of one,
and values are compared trimmed. A Panel run follows each Household to
later Waves through the Panel members it shares with them, and gives it
a Household ID (`H000001` and on) it keeps across runs.
`fz_wave_households()` counts each Wave's Households from the saved
Mapping, `fz_household_ids()` gives every Record its Household ID from
the last run, and `fz_household_events()` lists what happened to each
Household: `"new"`, `"split"` (first seen with members of `other`, which
another Household carried on), `"merged"` (its members went into
`other`) and `"ended"`.

## Usage

``` r
fz_wave_households(p)

fz_household_ids(p)

fz_household_events(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

Data frames. `fz_wave_households()`: `dataset`, `households`, `records`
and `alone` (Households of one) for each Wave with a Household column,
in date order. `fz_household_ids()`: `dataset`, `record_id`,
`household_id` and `source_value` (the Household column's value), Wave
by Wave. `fz_household_events()`: `household_id`, `dataset`, `kind` and
`other`, in order.
