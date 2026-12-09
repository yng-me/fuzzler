# Matching settings

Matching settings

## Usage

``` r
fz_match_settings(p)

fz_save_match_settings(p, common_value_limit = 1000, large_group_size = 10)
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- common_value_limit:

  A value shared by more Records than this is skipped by an Exact rule:
  it would pair everyone who has it, such as a shared office email.

- large_group_size:

  Match groups with more Records than this are flagged for a look.

## Value

`fz_match_settings()`: a list of the settings.
`fz_save_match_settings()`: `p`, invisibly.

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_save_match_settings(p, common_value_limit = 100)
fz_match_settings(p)
#> $commonValueLimit
#> [1] 100
#> 
#> $largeGroupSize
#> [1] 10
#> 
fz_close_project(p)
```
