# Create, open and close a Project

A Project is one `.fuzzle` file holding the imported Datasets, matching
configuration, results and review decisions for a single matching job.
It is a DuckDB database.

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
and refuses a file that already exists. `fz_open_project()` opens an
existing Project; it refuses Sealed and Locked projects and projects
from another schema version.

## Examples

``` r
path <- tempfile(fileext = ".fuzzle")
p <- fz_create_project(path)
fz_project_about(p)
#> $title
#> [1] "file1ba161e116f9"
#> 
#> $description
#> [1] ""
#> 
fz_close_project(p)
```
