
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fuzzler

<!-- badges: start -->

[![R-CMD-check](https://github.com/yng-me/fuzzler/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/yng-me/fuzzler/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

fuzzler finds Records that refer to the same real-world person or
organisation, either across two Datasets (linkage) or within one
(deduplication). Each matching job lives in one `.fuzzle` Project file
that you can close and pick up again later. Storage and matching run in
[DuckDB](https://duckdb.org).

Topics: `r` · `r-package` · `cran` · `record-linkage` · `deduplication` · `entity-resolution` · `fuzzy-matching` · `probabilistic-record-linkage` · `fellegi-sunter` · `duckdb` · `data-cleaning` · `panel-data`

## Installation

You can install the development version of fuzzler from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("yng-me/fuzzler")
```

## What it does

- **Import** CSV, TSV and Parquet files, or data frames, as Datasets.
- **Map and clean** Fields: names, dates, postcodes, phones, emails,
  addresses, coordinates and more, each with Cleaning steps for its
  type. Column profiles and suggested Fields help get started.
- **Match** with Exact rules, and with fuzzy matching: Blocking rules
  find Candidate pairs, and comparisons score them, weighted or
  probabilistic (Fellegi-Sunter, trained by EM), with hard rules and
  one-to-one linking.
- **Review** pairs between the thresholds with Verdicts and undo, try
  any pair under draft settings, and move thresholds without scoring
  again.
- **Export** results as Summary, Long, Wide, Pairs and Decisions tables,
  to CSV, TSV or Parquet with manifests, and evaluate a run against
  Labels.
- **Follow people over time** in Panels: Waves linked one after another,
  Panel IDs kept across runs, and Households.
- **Reuse** a setup on new data with Templates.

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

# 4. Match exactly on name and date of birth, and score near misses
fz_save_exact_rules(p, fz_exact_rule("name and date of birth", "name", "dob"))
fz_save_fuzzy_settings(p,
  blocking_rules = list(
    fz_blocking_rule("birth year", fz_key("dob", transform = "year")),
    fz_blocking_rule("postcode", "postcode")
  ),
  upper_threshold = 85, lower_threshold = 60
)

# 5. Run matching
fz_run_matching(p)
unlist(fz_matching_summary(p)[c("matchedRecords", "unmatchedRecords", "groups")])
#>   matchedRecords unmatchedRecords           groups 
#>               19                3               12

# 6. Each Record with its Match group
long <- fz_results(p, "long")
long[long$group_id <= 5, c("group_id", "dataset", "match_status", "name", "dob")]
#>    group_id  dataset match_status            name         dob
#> 1         1   clinic      matched    Amira Haddad  03/04/1987
#> 2         1   clinic      matched     Amira Hadad  03/04/1987
#> 3         1 registry      matched   Haddad, Amira  1987-04-03
#> 4         2   clinic      matched Tomasz Kowalski  1975-11-30
#> 5         2 registry      matched Tomasz Kowalski 30 Nov 1975
#> 6         3   clinic      matched   Grace O'Neill  12/09/1990
#> 7         3 registry      matched   Grace O’Neill  1990-09-12
#> 8         4   clinic      matched    Kwame Mensah  21/01/1968
#> 9         4 registry      matched    Kwame Mensah  1968-01-21
#> 10        5   clinic      matched          Li Wei  05/06/2001
#> 11        5 registry      matched          Wei Li  2001-06-05

fz_close_project(p)
```

The Project is an ordinary `.fuzzle` file: open it again with
`fz_open_project()` to carry on where you left off.

See `vignette("matching-two-datasets", package = "fuzzler")` for the
full walkthrough: column profiles and suggested Fields, cleaning
previews, fuzzy matching, trying a pair, Review, exports, Templates and
Panels.
