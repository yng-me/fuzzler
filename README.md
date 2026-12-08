
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fuzzler

<!-- badges: start -->

[![R-CMD-check](https://github.com/yng-me/fuzzler/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/yng-me/fuzzler/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

fuzzler finds Records that refer to the same real-world person or
organisation, either across two Datasets (linkage) or within one
(deduplication). Its functions follow the steps of the **Fuzzle**
desktop app and read and write the same `.fuzzle` Project files, so a
Project started in R can be continued in the app, and the other way
round. Storage and matching run in [DuckDB](https://duckdb.org).

## Installation

You can install the development version of fuzzler from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("yng-me/fuzzler")
```

## Example

Link a clinic’s patient list to a registry that should hold the same
people:

``` r
library(fuzzler)

clinic <- system.file("extdata", "clinic.csv", package = "fuzzler")
registry <- system.file("extdata", "registry.csv", package = "fuzzler")

# 1. Create a Project and import the Datasets
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, clinic, name = "clinic")
fz_import_csv(p, registry, name = "registry")

# 2. Map the Fields each Dataset supplies
fz_choose_datasets(p, "clinic", "registry")
fz_save_mapping(p, list(
  fz_field("name", "person_name", a = c("first_name", "last_name"), b = "full_name"),
  fz_field("dob", "date", a = "date_of_birth", b = "birth_date"),
  fz_field("postcode", "postcode", a = "postcode", b = "post_code")
))

# 3. Clean every Field with its type's default steps
fz_apply_cleaning(p)

# 4. Say which cleaned values must agree for a match
fz_save_exact_rules(p, list(
  fz_exact_rule("name and date of birth", "name", "dob"),
  fz_exact_rule("date of birth and postcode", "dob", "postcode")
))

# 5. Run matching
fz_run_matching(p)
fz_matching_summary(p)[c("matchedRecords", "unmatchedRecords", "groups")]
#> $matchedRecords
#> [1] 19
#> 
#> $unmatchedRecords
#> [1] 3
#> 
#> $groups
#> [1] 12
pairs <- fz_matched_pairs(p)
pairs$rules <- vapply(pairs$rules, paste, "", collapse = ", ")
pairs
#>     a  b                                              rules
#> 1   1  1 name and date of birth, date of birth and postcode
#> 2   2  2 name and date of birth, date of birth and postcode
#> 3   3  3 name and date of birth, date of birth and postcode
#> 4   4  4 name and date of birth, date of birth and postcode
#> 5   5  5                         date of birth and postcode
#> 6   6  6 name and date of birth, date of birth and postcode
#> 7   7  7 name and date of birth, date of birth and postcode
#> 8   9  8 name and date of birth, date of birth and postcode
#> 9  10  1                         date of birth and postcode
#> 10 11 10 name and date of birth, date of birth and postcode

fz_close_project(p)
```

The Project is an ordinary `.fuzzle` file: open it again with
`fz_open_project()`, or in the Fuzzle app, to carry on where you left
off.

See `vignette("matching-two-datasets", package = "fuzzler")` for the
full walkthrough, including cleaning previews and custom cleaning steps.
