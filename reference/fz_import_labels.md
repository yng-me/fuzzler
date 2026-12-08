# Import Labels

Replaces the Labels of the Mapping's Datasets with those in the CSV file
at `path`, which has columns `a`, `b` and `match`. `a` and `b` name a
Record of Dataset A and of Dataset B (both of the one Dataset when
deduplicating) by its Source ID, a composite one's parts joined with
`" · "`, or by Record ID when the Dataset has no Source ID. `match` is a
yes (`1`, `true`, `yes`, `y`, `match`, `matched`) or a no (`0`, `false`,
`no`, `n`, `non-match`, `nonmatch`, `no match`, `unmatched`). When a
pair is listed more than once, its last row counts. Labels are used only
by
[`fz_evaluate()`](https://yng-me.github.io/fuzzler/reference/fz_evaluate.md).

## Usage

``` r
fz_import_labels(p, path)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- path:

  A CSV file.

## Value

A list of counts: `labels` (distinct pairs now labelled),
`records_not_found` (rows naming a Record not in the Dataset) and
`invalid_rows` (rows whose flag is unclear, or pairing a Record with
itself).

## Details

A Panel's file also has columns `wave_a` and `wave_b`, naming each
Record's Wave by its Dataset's name or its reference date
(`"YYYY-MM-DD"`); a pair is kept earlier Wave first, and one naming no
Wave, or one Wave twice, is invalid.
