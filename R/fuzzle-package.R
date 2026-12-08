#' fuzzler: Record Linkage and Deduplication with 'DuckDB'
#'
#' Functions follow the Fuzzle desktop app's workflow and work on its
#' `.fuzzle` Project files. Start with [fz_create_project()] or
#' [fz_open_project()], then import Datasets with [fz_import_csv()] or
#' [fz_import_parquet()].
#'
#' Messages about each step can be silenced with `options(fuzzler.quiet = TRUE)`.
#' Errors carry the engine's code in `$code` and a class `fuzzler_<code>`, such
#' as `fuzzler_dataset_name_taken`.
#'
#' @keywords internal
"_PACKAGE"
