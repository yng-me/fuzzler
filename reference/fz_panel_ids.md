# Panel IDs

`fz_panel_ids()` gives every Record its Panel ID from the last Panel
run. `fz_panel_id_changes()` lists every change of a Record's Panel ID,
oldest first; changes are never removed. A member keeps the ID its
Records held, earliest Record first, else one brought in from a Wave's
Panel ID column; where two members claim one ID the earlier keeps it,
and a member left with none takes the next number not yet given out.

## Usage

``` r
fz_panel_ids(p)

fz_panel_id_changes(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

`fz_panel_ids()`: a data frame of `dataset`, `record_id` and `panel_id`,
Wave by Wave in date order; no rows when the last run was not a Panel.
`fz_panel_id_changes()`: a data frame of `changed_at`, `dataset`,
`record_id`, `old` (for a clash, the ID brought in), `new` and `reason`
(`"split"`, `"joined"` or `"broughtInClash"`).
