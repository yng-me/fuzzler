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
