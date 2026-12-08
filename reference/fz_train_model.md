# Train the probabilistic scoring Model

Probabilistic scoring weighs each Field's Comparison level by how often
true matches show it (m) against how often random pairs do (u).
`fz_train_model()` estimates those from the Candidate pairs of the saved
fuzzy settings and a seeded random sample of all pairs, and saves the
Model. A Model trained from the same Cleaning, Blocking rules and
comparisons is kept as it is. A Panel's Model learns from each Wave with
the one before, and a run keeps it when only the Waves changed.
[`fz_run_matching()`](https://yng-me.github.io/fuzzler/reference/fz_run_matching.md)
trains it when needed. `fz_model()` returns the saved Model.

## Usage

``` r
fz_train_model(p)

fz_model(p)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

## Value

`fz_train_model()` and `fz_model()`: the Model as a list in the app's
shape (`prior`, and per Field the `m` and `u` of each level), or `NULL`
from `fz_model()` before any Training.
