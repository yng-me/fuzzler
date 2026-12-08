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

## 2. Map the Fields

A Field is a named variable used for matching, with a Field type. Each
Dataset supplies its source: one column, or several joined with a space.
Here the clinic splits names into two columns while the registry keeps
one.

``` r

fz_choose_datasets(p, "clinic", "registry")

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

## 5. Run matching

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
#> [1] 19
#> 
#> $unmatchedRecords
#> [1] 3
#> 
#> $groups
#> [1] 12
#> 
#> $largestGroup
#> [1] 3
do.call(rbind, lapply(summary$pairsPerRule, as.data.frame))
#>                         rule pairs
#> 1             same clinic id     4
#> 2     name and date of birth     8
#> 3 date of birth and postcode    10
```

[`fz_matched_pairs()`](https://yng-me.github.io/fuzzler/reference/fz_matched_pairs.md)
lists the pairs that matched, by Record ID in each Dataset, with every
rule that held. Joining them back to the Records shows who was matched:

``` r

pairs <- fz_matched_pairs(p)
pairs$rules <- vapply(pairs$rules, paste, "", collapse = ", ")

a <- fz_records(p, "clinic")[, c("record_id", "first_name", "last_name")]
b <- fz_records(p, "registry")[, c("record_id", "full_name")]
matched <- merge(merge(pairs, a, by.x = "a", by.y = "record_id"), b, by.x = "b", by.y = "record_id")
matched[order(matched$a), c("first_name", "last_name", "full_name", "rules")]
#>    first_name last_name       full_name
#> 1       Amira    Haddad   Haddad, Amira
#> 3      Tomasz  Kowalski Tomasz Kowalski
#> 4       Grace   O'Neill   Grace O’Neill
#> 5       Kwame    Mensah    Kwame Mensah
#> 6          Li       Wei          Wei Li
#> 7     Siobhan    Murphy  Siobhan Murphy
#> 8        Ravi     Patel     Ravi  Patel
#> 9       Jonas      Berg   Mr Jonas Berg
#> 2       Amira     Hadad   Haddad, Amira
#> 10     Fatima    Okafor   Fatima Okafor
#>                                                                 rules
#> 1  same clinic id, name and date of birth, date of birth and postcode
#> 3                  name and date of birth, date of birth and postcode
#> 4  same clinic id, name and date of birth, date of birth and postcode
#> 5                  name and date of birth, date of birth and postcode
#> 6                                          date of birth and postcode
#> 7  same clinic id, name and date of birth, date of birth and postcode
#> 8                  name and date of birth, date of birth and postcode
#> 9                  name and date of birth, date of birth and postcode
#> 2                                          date of birth and postcode
#> 10 same clinic id, name and date of birth, date of birth and postcode
```

Two clinic Records, *Amira Haddad* and *Amira Hadad*, both matched the
registry’s *Haddad, Amira*: the first through every rule, the second,
misspelt, through her date of birth and postcode alone. All three are
one Match group. *Li Wei* and *Wei Li* matched through date of birth and
postcode, though their names are in a different order. Three Records
stay unmatched: *Hannah Schmidt*, who is in the registry only, and two
clinic patients the registry does not hold.

## 6. Come back later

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
