# Hard rules

A Hard rule makes a pair a Non-match, whatever its Score or Exact rules
say, when its condition holds: the Field's values are both filled and
differ, or are numbers (or years) more than `amount` apart. A Verdict
overrides it.

## Usage

``` r
fz_hard_rule(field, part = NULL, amount = NULL, enabled = TRUE)
```

## Arguments

- field:

  A Field's name.

- part:

  One of its parts, or `NULL`.

- amount:

  `NULL` for "differs", or the most two values may be apart.

- enabled:

  Whether the rule applies.

## Value

A `fuzzle_hard_rule`.
