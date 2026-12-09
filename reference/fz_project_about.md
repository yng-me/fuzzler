# A Project's title and description

Until a title is saved, a Project is titled after its file's name and
has no description. Renaming a Project leaves its file's name alone.

## Usage

``` r
fz_project_about(p)

fz_save_project_about(p, title, description = "")
```

## Arguments

- p:

  A `fuzzle_project` from
  [`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
  or
  [`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md).

- title:

  The new title; outer spaces are dropped, and it may not be blank.

- description:

  The new description, kept as written.

## Value

`fz_project_about()`: a list with `title` and `description`.
`fz_save_project_about()`: `p`, invisibly.

## Examples

``` r
p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_save_project_about(p, "Clinic linkage", "Clinic patients against the registry")
fz_project_about(p)
#> $title
#> [1] "Clinic linkage"
#> 
#> $description
#> [1] "Clinic patients against the registry"
#> 
fz_close_project(p)
```
