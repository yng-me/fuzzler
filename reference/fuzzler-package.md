# fuzzler: Record Linkage and Deduplication with 'DuckDB'

Functions follow the Fuzzle desktop app's workflow and work on its
`.fuzzle` Project files. Start with
[`fz_create_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md)
or
[`fz_open_project()`](https://yng-me.github.io/fuzzler/reference/fz_create_project.md),
then import Datasets with
[`fz_import_csv()`](https://yng-me.github.io/fuzzler/reference/fz_import_csv.md)
or
[`fz_import_parquet()`](https://yng-me.github.io/fuzzler/reference/fz_import_parquet.md).

## Details

Messages about each step can be silenced with
`options(fuzzler.quiet = TRUE)`. Errors carry the engine's code in
`$code` and a class `fuzzler_<code>`, such as
`fuzzler_dataset_name_taken`.

## See also

Useful links:

- <https://yng-me.github.io/fuzzler/>

- <https://github.com/yng-me/fuzzler>

- Report bugs at <https://github.com/yng-me/fuzzler/issues>

## Author

**Maintainer**: Bhas Abdulsamad <aeabdulsamad@gmail.com>
([ORCID](https://orcid.org/0009-0002-5891-8124)) \[copyright holder\]

Authors:

- Bhas Abdulsamad <aeabdulsamad@gmail.com>
  ([ORCID](https://orcid.org/0009-0002-5891-8124)) \[copyright holder\]
