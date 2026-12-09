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
  blocking_rules = list(fz_blocking_rule("birth year", fz_key("dob", transform = "year"))),
  scoring = "probabilistic"
)
model <- fz_train_model(p)
#> Blocking rule 'birth year': 10 Candidate pairs.
#> Training the probabilistic Model.
model$prior
#> [1] 0.01666664
fz_close_project(p)
```
