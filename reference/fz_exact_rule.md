# Exact rules

An Exact rule is a named list of Fields, or Field parts, whose cleaned
values must all be equal, and filled, for two Records to match. A pair
matches when any switched-on rule holds. A value shared by more Records
than the Common-value limit (see
[`fz_save_match_settings()`](https://yng-me.github.io/fuzzler/reference/fz_match_settings.md))
is skipped.

## Usage

``` r
fz_exact_rule(name, ..., enabled = TRUE)

fz_term(field, part = NULL)

fz_exact_rules(p)

fz_save_exact_rules(p, rules)
```

## Arguments

- name:

  The rule's name, unique ignoring case.

- ...:

  The Fields it compares: Field names, or `fz_term()`s for a part such
  as a date's year.

- enabled:

  Whether the rule runs.

- field:

  A Field's name.

- part:

  One of its parts, such as `"year"` of a date or `"family"` of a person
  name; `NULL` for the whole value.

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- rules:

  A list of rules from `fz_exact_rule()`, in order.

## Value

`fz_exact_rule()`: a `fz_exact_rule`. `fz_exact_rules()`: a list of
them. `fz_save_exact_rules()`: `p`, invisibly.

## Examples

``` r
fz_exact_rule("same id", "national_id")
#> <fuzzle exact rule> same id: national_id
fz_exact_rule("name and birth year", "family_name", fz_term("dob", "year"))
#> <fuzzle exact rule> name and birth year: family_name + dob$year
```
