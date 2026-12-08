# Create, open and close a Project

A Project is one `.fuzzle` file holding the imported Datasets, matching
configuration, results and review decisions for a single matching job.
It is the same file the Fuzzle desktop app opens.

## Usage

``` r
fz_create_project(path, threads = NULL, memory_limit = NULL)

fz_open_project(path, threads = NULL, memory_limit = NULL)

fz_close_project(p)
```

## Arguments

- path:

  Path to the `.fuzzle` file.

- threads:

  Threads DuckDB may use; `NULL` lets DuckDB decide.

- memory_limit:

  Memory DuckDB may use, such as `"4GB"`; `NULL` lets DuckDB decide.

- p:

  A `fuzzle_project` from `fz_create_project()` or `fz_open_project()`.

## Value

A `fuzzle_project` handle, passed as the first argument to every other
`fz_` function. `fz_close_project()` returns `NULL` invisibly.

## Details

`fz_create_project()` adds the `.fuzzle` extension when `path` lacks it
and refuses a file that already exists. `fz_open_project()` opens a
Project the app or this package made; it refuses Sealed and Locked
projects, Panel projects, and projects from another version of Fuzzle.

## Examples

``` r
path <- tempfile(fileext = ".fuzzle")
p <- fz_create_project(path)
fz_project_about(p)
#> $title
#> [1] "file1b9b54609d0d"
#> 
#> $description
#> [1] ""
#> 
fz_close_project(p)
```
