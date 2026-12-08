# How a Field is compared and weighed

Each scored Field has a Comparator that sets its Comparison level
(exact, close, partial, disagree or missing), and a weight. Comparators
that measure a similarity have cut-offs for close and partial. Anything
left `NULL` takes the default for the Field's type.

## Usage

``` r
fz_comparison(
  field,
  comparator = NULL,
  weight = NULL,
  close = NULL,
  partial = NULL,
  distance = NULL,
  enabled = TRUE,
  term_frequency = FALSE
)
```

## Arguments

- field:

  A Field's name.

- comparator:

  The Comparator.

- weight:

  How much the Field's agreement counts.

- close, partial:

  Similarity cut-offs, from 0 to 1.

- distance:

  For `"distance"`: metres within which two points are exact, close and
  partial, as `c(exact = 50, close = 250, partial = 1000)`.

- enabled:

  Whether the Field is scored.

- term_frequency:

  Under probabilistic scoring, weigh an exact agreement by how rare the
  shared value is.

## Value

A `fuzzle_comparison`.

## Details

Comparators: `"jaro_winkler"`, `"person_name"`, `"date"`, `"address"`,
`"id"`, `"email"`, `"phone"`, `"postcode"`, `"organisation"`, `"exact"`,
`"distance"` (with `distance`), `"area_code"` and `"age"`.
