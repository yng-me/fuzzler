# Matching two datasets

**`fuzzler`** finds Records that refer to the same real-world person or
organisation, either across two Datasets (linkage) or within one
(deduplication). Its functions follow the steps of the **Fuzzle**
desktop app (not published yet), and they read and write the same
`.fuzzle` Project files, so you can start a Project in R and continue it
in the app, or the other way round.

This vignette links two small, made-up Datasets: a clinic’s patient
list, and a registry that should hold the same people. Neither was typed
the same way:

``` r

library(fuzzler)

clinic <- system.file("extdata", "clinic.csv", package = "fuzzler")
registry <- system.file("extdata", "registry.csv", package = "fuzzler")
```

## 1. Create a Project and import the Datasets

A Project is one `.fuzzle` file holding the imported Datasets, the
matching configuration, the results and any review decisions. Every
other `fz_` function takes the Project as its first argument.

``` r

p <- fz_create_project(file.path(tempdir(), "clinic-linkage.fuzzle"))
```

[`fz_preview_csv()`](https://yng-me.github.io/fuzzler/reference/fz_import_csv.md)
shows how a file would be read, without importing it. The delimiter,
header and encoding are detected:

``` r

preview <- fz_preview_csv(p, registry)
preview$format
#> $delimiter
#> [1] ","
#> 
#> $hasHeader
#> [1] TRUE
#> 
#> $encoding
#> [1] "utf-8"
head(preview$rows, 3)
#>   registry_ref       full_name  birth_date post_code clinic_id
#> 1        R-100   Haddad, Amira  1987-04-03    ls14ap    P-0001
#> 2        R-101 Tomasz Kowalski 30 Nov 1975    M1 2AB      <NA>
#> 3        R-102   Grace O’Neill  1990-09-12   NW1 6XE    p 0003
```

Importing copies the file into the Project. Every CSV column is kept as
text, exactly as written, and Records are numbered from 1 in file order:

``` r

fz_import_csv(p, clinic, name = "clinic")
fz_import_csv(p, registry, name = "registry")

fz_datasets(p)[, c("id", "name", "kind", "row_count")]
#>   id     name kind row_count
#> 1  1   clinic  csv        12
#> 2  2 registry  csv        10
fz_records(p, "registry", n = 3)
#>   record_id registry_ref       full_name  birth_date post_code clinic_id
#> 1         1        R-100   Haddad, Amira  1987-04-03    ls14ap    P-0001
#> 2         2        R-101 Tomasz Kowalski 30 Nov 1975    M1 2AB      <NA>
#> 3         3        R-102   Grace O’Neill  1990-09-12   NW1 6XE    p 0003
```

`search` finds Records holding a value in any column, ignoring case:

``` r

fz_records(p, "clinic", search = "amira")
#>   record_id patient_id first_name last_name date_of_birth postcode
#> 1         1     P-0001      Amira    Haddad    03/04/1987  LS1 4AP
#> 2        10     P-0010      Amira     Hadad    03/04/1987  LS1 4AP
#>                      email
#> 1 amira.haddad@example.org
#> 2                     <NA>
```

Data already in R imports the same way, without writing a file first.
Its columns keep their types:

``` r

fz_import_data_frame(p, my_data_frame, name = "survey")
```

Parquet files import with
[`fz_import_parquet()`](https://yng-me.github.io/fuzzler/reference/fz_import_parquet.md).

## 2. Map the Fields

A Field is a named variable used for matching, with a Field type. Each
Dataset supplies its source: one column, or several joined with a space.

A column profile summarises each column’s values, which helps decide
what to match on: how many are blank, how many differ, and what kind of
value the column holds.

``` r

fz_profile(p, "clinic")[, c("name", "blank_count", "approx_distinct", "value_kind")]
#>            name blank_count approx_distinct value_kind
#> 1    patient_id           0              12       text
#> 2    first_name           0              11       text
#> 3     last_name           0              12       text
#> 4 date_of_birth           0              11       text
#> 5      postcode           0              11       text
#> 6         email           4               5      email
```

[`fz_suggest_fields()`](https://yng-me.github.io/fuzzler/reference/fz_suggest_fields.md)
drafts Fields from column names and profiles. It pairs columns that mean
the same thing (`date_of_birth` and `birth_date`, both dates of birth)
or have nearly the same name, and types them. Nothing is saved:

``` r

fz_choose_datasets(p, "clinic", "registry")
fz_suggest_fields(p, "clinic", "registry")
#> [[1]]
#> <fuzzle field> date_of_birth (date)
#>   A: date_of_birth 
#>   B: birth_date 
#>   cleaning: placeholders, trim, readDate 
#> 
#> [[2]]
#> <fuzzle field> postcode (postcode)
#>   A: postcode 
#>   B: post_code 
#>   cleaning: placeholders, uppercase, lettersAndDigits
```

The suggestions are a start: they missed that `first_name` and
`last_name` together are the registry’s `full_name`, and that
`patient_id` is the registry’s `clinic_id`. Here the clinic splits names
into two columns while the registry keeps one, so the Mapping is written
out in full:

``` r


fz_save_mapping(p, list(
  fz_field("clinic_id", "id", a = "patient_id", b = "clinic_id"),
  fz_field("name", "person_name", a = c("first_name", "last_name"), b = "full_name"),
  fz_field("dob", "date", a = "date_of_birth", b = "birth_date"),
  fz_field("postcode", "postcode", a = "postcode", b = "post_code")
))
```

## 3. Clean

Each Field type comes with default Cleaning steps that turn its values
into comparable ones. The imported data is never changed.

``` r

fz_default_cleaning("person_name")
#> [[1]]
#> <fuzzle step> placeholders: {"values":["N/A","NA","NULL","NONE","UNKNOWN","-","?",".","0000-00-00"]}
#> 
#> [[2]]
#> <fuzzle step> trim
#> 
#> [[3]]
#> <fuzzle step> collapseSpaces
#> 
#> [[4]]
#> <fuzzle step> lowercase
#> 
#> [[5]]
#> <fuzzle step> removeAccents
#> 
#> [[6]]
#> <fuzzle step> commaNameOrder
#> 
#> [[7]]
#> <fuzzle step> punctuation
#> 
#> [[8]]
#> <fuzzle step> removeWords: {"words":["mr","mrs","ms","miss","mx","dr","prof","sir","dame","lord","lady","rev","revd","fr"]}
#> 
#> [[9]]
#> <fuzzle step> removeTrailingWords: {"words":["jr","jnr","sr","snr","ii","iii","iv","phd","md","esq","obe","mbe","cbe"]}
```

[`fz_preview_cleaning()`](https://yng-me.github.io/fuzzler/reference/fz_preview_cleaning.md)
shows what Cleaning makes of one Field on one side. Person names lose
titles and punctuation, `Family, Given` is put in order, and the name is
split into parts:

``` r

fz_preview_cleaning(p, "name", side = "b")$rows
#>    record_id             raw         cleaned   given middle   family
#> 1          1   Haddad, Amira    amira haddad   amira   <NA>   haddad
#> 2          2 Tomasz Kowalski tomasz kowalski  tomasz   <NA> kowalski
#> 3          3   Grace O’Neill    grace oneill   grace   <NA>   oneill
#> 4          4    Kwame Mensah    kwame mensah   kwame   <NA>   mensah
#> 5          5          Wei Li          wei li     wei   <NA>       li
#> 6          6  Siobhan Murphy  siobhan murphy siobhan   <NA>   murphy
#> 7          7     Ravi  Patel      ravi patel    ravi   <NA>    patel
#> 8          8   Mr Jonas Berg      jonas berg   jonas   <NA>     berg
#> 9          9  Hannah Schmidt  hannah schmidt  hannah   <NA>  schmidt
#> 10        10   Fatima Okafor   fatima okafor  fatima   <NA>   okafor
```

Dates written several ways all become `YYYY-MM-DD`, and values meaning
“unknown” become blank:

``` r

fz_preview_cleaning(p, "dob", side = "a")$rows[, c("raw", "cleaned")]
#>           raw    cleaned
#> 1  03/04/1987 1987-04-03
#> 2  1975-11-30 1975-11-30
#> 3  12/09/1990 1990-09-12
#> 4  21/01/1968 1968-01-21
#> 5  05/06/2001 2001-06-05
#> 6  30/12/1955 1955-12-30
#> 7  17/08/1983 1983-08-17
#> 8     unknown       <NA>
#> 9  09/02/1979 1979-02-09
#> 10 03/04/1987 1987-04-03
#> 11 25/07/1994 1994-07-25
#> 12 14/03/1962 1962-03-14
```

Any step can be changed or added. For example, to read dates written
month first, give the Field its own steps:

``` r

fz_field("dob", "date", a = "date_of_birth", b = "birth_date", cleaning = list(
  fz_step_placeholders(),
  fz_step_trim(),
  fz_step_read_date(day_first = FALSE)
))
```

When the Mapping is right, apply Cleaning. It cleans every Field of both
Datasets and stores the result, ready for matching:

``` r

fz_apply_cleaning(p)
fz_cleaning_status(p)
#> [1] "up_to_date"
fz_cleaned_records(p, "a", n = 3)
#>   record_id clinic_id            name name__given name__middle name__family
#> 1         1     P0001    amira haddad       amira         <NA>       haddad
#> 2         2     P0002 tomasz kowalski      tomasz         <NA>     kowalski
#> 3         3     P0003    grace oneill       grace         <NA>       oneill
#>          dob dob__year dob__month dob__day postcode
#> 1 1987-04-03      1987         04       03   LS14AP
#> 2 1975-11-30      1975         11       30    M12AB
#> 3 1990-09-12      1990         09       12   NW16XE
```

## 4. Exact rules

An Exact rule lists Fields, or parts of them, whose cleaned values must
all be equal, and filled, for two Records to match. A pair matches when
any rule holds.
[`fz_term()`](https://yng-me.github.io/fuzzler/reference/fz_exact_rule.md)
picks a part, such as the family name of a person name or the year of a
date.

``` r

fz_save_exact_rules(p, list(
  fz_exact_rule("same clinic id", "clinic_id"),
  fz_exact_rule("name and date of birth", "name", "dob"),
  fz_exact_rule("date of birth and postcode", "dob", "postcode"),
  fz_exact_rule("family name and birth year", fz_term("name", "family"), fz_term("dob", "year"),
    enabled = FALSE)
))
fz_exact_rules(p)
#> [[1]]
#> <fuzzle exact rule> same clinic id: clinic_id
#> 
#> [[2]]
#> <fuzzle exact rule> name and date of birth: name + dob
#> 
#> [[3]]
#> <fuzzle exact rule> date of birth and postcode: dob + postcode
#> 
#> [[4]]
#> <fuzzle exact rule> family name and birth year (off): name$family + dob$year
```

A value shared by many Records, such as a shared office email, would
pair everyone who has it. Values held by more Records than the
Common-value limit are skipped:

``` r

fz_save_match_settings(p, common_value_limit = 100, large_group_size = 10)
```

## 5. Fuzzy matching

Exact rules find only Records whose values agree exactly once cleaned.
Fuzzy matching also finds near misses, such as a misspelt name. It works
in three steps:

1.  **Blocking** finds Candidate pairs: Records sharing the value of a
    Blocking rule’s keys, here the sound of the family name, the year of
    birth, or the postcode. Only Candidate pairs are compared, so
    matching stays fast on large Datasets.
2.  **Comparing** gives each Field of a Candidate pair a Comparison
    level (exact, close, partial, disagree or missing) and a Score from
    0 to 100, weighing each Field by how much its agreement counts. A
    Field given no comparison is compared with its type’s defaults.
3.  **Bands** sort the pairs: those scoring at least the upper threshold
    are a Match, those below the lower threshold a Non-match, and those
    between go to Review. A Hard rule makes a pair a Non-match whatever
    its Score, here when the two years of birth are more than one year
    apart.

With fuzzy matching to find near misses, the broad Exact rule on date of
birth and postcode alone can go: a pair it would match is scored
instead.

``` r

fz_save_exact_rules(p, list(
  fz_exact_rule("same clinic id", "clinic_id"),
  fz_exact_rule("name and date of birth", "name", "dob")
))

fz_save_fuzzy_settings(p,
  blocking_rules = list(
    fz_blocking_rule("family name sound", fz_key("name", "family", "soundex")),
    fz_blocking_rule("birth year", fz_key("dob", transform = "year")),
    fz_blocking_rule("postcode", "postcode")
  ),
  hard_rules = list(fz_hard_rule("dob", "year", amount = 1)),
  upper_threshold = 95, lower_threshold = 60
)
```

[`fz_try_pair()`](https://yng-me.github.io/fuzzler/reference/fz_try_pair.md)
scores any two Records, before running, to see what the settings make of
them. The misspelt *Amira Hadad* (clinic Record 10) against the
registry’s *Haddad, Amira* (Record 1):

``` r

trial <- fz_try_pair(p, 10, 1)
trial$fields[, c("field", "a", "b", "level", "points")]
#>       field           a            b level points
#> 1 clinic_id       P0010        P0001 close     24
#> 2      name amira hadad amira haddad close     16
#> 3       dob  1987-04-03   1987-04-03 exact     30
#> 4  postcode      LS14AP       LS14AP exact     20
trial[c("score", "band")]
#> $score
#> [1] 90
#> 
#> $band
#> [1] "review"
```

Settings can be tried without saving them, for example a lower
threshold:

``` r

draft <- fz_fuzzy_settings(p)
draft$upperThreshold <- 85
fz_try_pair(p, 10, 1, draft)$band
#> [1] "match"
```

Fuzzy matching can also score probabilistically, learning from the data
how much each Field’s agreement says (`scoring = "probabilistic"`; see
[`fz_train_model()`](https://yng-me.github.io/fuzzler/reference/fz_train_model.md)).

## 6. Run matching

``` r

fz_run_matching(p)
fz_matching_status(p)
#> [1] "up_to_date"
```

The summary gives the key figures of the run:

``` r

summary <- fz_matching_summary(p)
summary[c("matchedRecords", "unmatchedRecords", "groups", "largestGroup")]
#> $matchedRecords
#> [1] 16
#> 
#> $unmatchedRecords
#> [1] 6
#> 
#> $groups
#> [1] 14
#> 
#> $largestGroup
#> [1] 2
unlist(summary$bands)
#>  matched   review nonMatch 
#>        8        2        0
```

## 7. Review

Pairs in Review wait for a person to decide.
[`fz_review_pairs()`](https://yng-me.github.io/fuzzler/reference/fz_set_verdicts.md)
lists those still without a Verdict:

``` r

fz_review_pairs(p)
#>    a b    score rules
#> 1  5 5 94.28571      
#> 2 10 1 90.00000
```

[`fz_pair_details()`](https://yng-me.github.io/fuzzler/reference/fz_pair_details.md)
shows both Records as imported and how each Field scored. Clinic Record
5 against registry Record 5 is *Li Wei* and *Wei Li*, the same name in
the other order:

``` r

details <- fz_pair_details(p, 5, 5)
details$fields[, c("field", "a", "b", "level", "points")]
#>       field          a          b   level   points
#> 1 clinic_id      P0005       <NA> missing  0.00000
#> 2      name     li wei     wei li   close 22.85714
#> 3       dob 2001-06-05 2001-06-05   exact 42.85714
#> 4  postcode     EH11YZ     EH11YZ   exact 28.57143
details$score
#> [1] 94.28571
```

Verdicts decide pairs. Both are the same person, so both are judged
Matched;
[`fz_update_groups()`](https://yng-me.github.io/fuzzler/reference/fz_set_verdicts.md)
then rebuilds the Match groups without scoring again. Every Verdict is
logged in the Decisions, and
[`fz_undo()`](https://yng-me.github.io/fuzzler/reference/fz_set_verdicts.md)
takes the last one back.

``` r

fz_set_verdicts(p, a = c(5, 10), b = c(5, 1), verdict = "matched")
#> [1] 2
fz_update_groups(p)
fz_review_status(p)
#> $to_review
#> [1] 0
#> 
#> $uncertain
#> [1] 0
#> 
#> $matched
#> [1] 2
#> 
#> $unmatched
#> [1] 0
#> 
#> $pending
#> [1] 0
```

Thresholds can also move after a run, without scoring again.
[`fz_band_counts()`](https://yng-me.github.io/fuzzler/reference/fz_band_counts.md)
shows how many pairs each Band would hold, and
[`fz_apply_thresholds()`](https://yng-me.github.io/fuzzler/reference/fz_band_counts.md)
applies them:

``` r

unlist(fz_band_counts(p, upper = 90, lower = 60))
#>  matched   review nonMatch 
#>       10        0        0
```

## 8. Results

[`fz_results()`](https://yng-me.github.io/fuzzler/reference/fz_results.md)
gives the results as the app exports them. The Long table has one row
per Record, with its Match group and status, and the Fields as imported:

``` r

long <- fz_results(p, "long")
long[, c("group_id", "dataset", "record_id", "match_status", "name", "dob")]
#>    group_id  dataset record_id match_status            name         dob
#> 1         1   clinic         1      matched    Amira Haddad  03/04/1987
#> 2         1   clinic        10      matched     Amira Hadad  03/04/1987
#> 3         1 registry         1      matched   Haddad, Amira  1987-04-03
#> 4         2   clinic         2      matched Tomasz Kowalski  1975-11-30
#> 5         2 registry         2      matched Tomasz Kowalski 30 Nov 1975
#> 6         3   clinic         3      matched   Grace O'Neill  12/09/1990
#> 7         3 registry         3      matched   Grace O’Neill  1990-09-12
#> 8         4   clinic         4      matched    Kwame Mensah  21/01/1968
#> 9         4 registry         4      matched    Kwame Mensah  1968-01-21
#> 10        5   clinic         5      matched          Li Wei  05/06/2001
#> 11        5 registry         5      matched          Wei Li  2001-06-05
#> 12        6   clinic         6      matched  Siobhan Murphy  30/12/1955
#> 13        6 registry         6      matched  Siobhan Murphy  1955-12-30
#> 14        7   clinic         7      matched      Ravi Patel  17/08/1983
#> 15        7 registry         7      matched     Ravi  Patel  1983-08-17
#> 16        8   clinic         8    unmatched     Elena Rossi     unknown
#> 17        9   clinic         9      matched      Jonas Berg  09/02/1979
#> 18        9 registry         8      matched   Mr Jonas Berg  1979-02-09
#> 19       10   clinic        11      matched   Fatima Okafor  25/07/1994
#> 20       10 registry        10      matched   Fatima Okafor  1994-07-25
#> 21       11   clinic        12    unmatched    Daniel Novak  14/03/1962
#> 22       12 registry         9    unmatched  Hannah Schmidt  1999-10-01
```

Two clinic Records, *Amira Haddad* and *Amira Hadad*, are one Match
group with the registry’s *Haddad, Amira*. *Li Wei* and *Wei Li* are one
group, though their names are in a different order. Three Records stay
unmatched: *Hannah Schmidt*, who is in the registry only, and two clinic
patients the registry does not hold.

Other tables are `"summary"`, `"wide"` (one row per Match group),
`"pairs"` and `"decisions"`.
[`fz_export()`](https://yng-me.github.io/fuzzler/reference/fz_results.md)
writes them as CSV, TSV or Parquet files, each with a manifest of the
settings that made it:

``` r

folder <- file.path(tempdir(), "clinic-results")
dir.create(folder)
fz_export(p, folder, tables = c("summary", "long", "pairs"))
list.files(folder)
#> [1] "long.csv"              "long.manifest.json"    "pairs.csv"            
#> [4] "pairs.manifest.json"   "summary.csv"           "summary.manifest.json"
```

## 9. Reuse the setup with a Template

A Template saves the Mapping, its Cleaning, the rules and the settings
as a JSON file, without any data, to reuse on next year’s files. The
Fuzzle app reads the same Templates.

``` r

template <- file.path(tempdir(), "clinic-linkage.json")
fz_save_template(p, template)
```

Loading it into another Project finds each column by name, ignoring
case, and lists any it could not find:

``` r

q <- fz_create_project(file.path(tempdir(), "clinic-panel.fuzzle"))
fz_import_csv(q, clinic, name = "clinic")
fz_import_csv(q, registry, name = "registry")
fz_choose_datasets(q, "clinic", "registry")
loaded <- fz_load_template(q, template)
nrow(loaded$missing)
#> [1] 0
```

## 10. Follow people over time: Panels

A Panel follows the same people through Datasets collected at different
times, its Waves. Each Wave is linked one-to-one with the one before,
and every person, a Panel member, gets a Panel ID that later runs keep,
as Waves are added.

Here the clinic list and the registry become two Waves, a year apart:

``` r

fz_convert_to_panel(q, "2024-01-01", "2025-01-01")
fz_apply_cleaning(q)
fz_run_matching(q)
ids <- fz_panel_ids(q)
ids[ids$panel_id %in% c("1", "10"), ]
#>    dataset record_id panel_id
#> 1        1         1        1
#> 10       1        10       10
#> 13       2         1        1
```

*Amira Haddad* has Panel ID 1 in both Waves. Links between Waves are
one-to-one, so her misspelt duplicate, clinic Record 10, is a Panel
member of her own, seen in the first Wave only.

More Waves are added with
[`fz_choose_waves()`](https://yng-me.github.io/fuzzler/reference/fz_wave.md)
and
[`fz_wave()`](https://yng-me.github.io/fuzzler/reference/fz_wave.md),
which can also bring in Panel IDs from an earlier system, and follow
Households through a Wave’s Household column (see
[`fz_household_ids()`](https://yng-me.github.io/fuzzler/reference/fz_wave_households.md)).

``` r

fz_close_project(q)
```

## 11. Come back later

The Project is an ordinary file. Close it when done, and open it again,
in R with
[`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
or in the Fuzzle app, to carry on where you left off:

``` r

path <- p$path
fz_close_project(p)

p <- fz_open_project(path)
fz_project_about(p)
#> $title
#> [1] "clinic-linkage"
#> 
#> $description
#> [1] ""
fz_close_project(p)
```
