# Blocking rules and keys

A Blocking rule is a named list of keys that must all be equal for two
Records to become a Candidate pair; only Candidate pairs are compared
and scored. A key is a Field, or one of its parts, optionally
transformed: its first characters, its Soundex or Double Metaphone code,
a date's year, the Grid cell a point falls in (points in neighbouring
cells share a Block too), or an Area code's first levels. A key value
shared by more Records than the Common-value limit is skipped.

## Usage

``` r
fz_blocking_rule(name, ..., enabled = TRUE)

fz_key(field, part = NULL, transform = "whole", count = NULL, metres = NULL)
```

## Arguments

- name:

  The rule's name.

- ...:

  Its keys, from `fz_key()`, or Field names for whole values.

- enabled:

  Whether the rule runs.

- field:

  A Field's name.

- part:

  One of its parts, or `NULL` for the whole value.

- transform:

  One of `"whole"`, `"first_chars"`, `"soundex"`, `"double_metaphone"`,
  `"year"`, `"grid_cell"` or `"first_levels"`.

- count:

  Characters for `"first_chars"`, levels for `"first_levels"`.

- metres:

  The Grid cell's size, for `"grid_cell"`.

## Value

A `fuzzle_blocking_rule`, or a key.

## Examples

``` r
fz_blocking_rule("family name sound and birth year",
  fz_key("name", "family", "soundex"), fz_key("dob", transform = "year"))
#> <fuzzle blocking rule> family name sound and birth year: name$family [soundex] + dob [year]
```
