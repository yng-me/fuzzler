# The default Cleaning of a Field type

The steps a new Field of `type` starts with, as in the app.

## Usage

``` r
fz_default_cleaning(type)
```

## Arguments

- type:

  The Field type: one of `"person_name"`, `"given_name"`,
  `"family_name"`, `"organisation_name"`, `"date"`, `"address"`,
  `"postcode"`, `"coordinates"`, `"area_code"`, `"age"`, `"id"`,
  `"phone"`, `"email"`, `"free_text"` or `"categorical"` (or the app's
  camelCase).

## Value

A list of `fuzzle_step`s.

## Examples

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
#> 
```
