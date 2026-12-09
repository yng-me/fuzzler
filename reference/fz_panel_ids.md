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
fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
fz_apply_cleaning(p)
#> Cleaned 12 records (Wave 1).
#> Cleaned 10 records (Wave 2).
fz_run_matching(p)
#> Blocking rule 'family name sound' (Waves 1–2): 9 Candidate pairs.
#> Blocking rule 'birth year' (Waves 1–2): 10 Candidate pairs.
#> Matching found 9 Match groups of two or more, holding 18 records.
head(fz_panel_ids(p))
#>   dataset record_id panel_id
#> 1       1         1        1
#> 2       1         2        2
#> 3       1         3        3
#> 4       1         4        4
#> 5       1         5        5
#> 6       1         6        6
fz_panel_id_changes(p)
#> [1] changed_at dataset    record_id  old        new        reason    
#> <0 rows> (or 0-length row.names)
fz_close_project(p)
```
