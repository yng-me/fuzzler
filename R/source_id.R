# Choosing a Dataset's Source ID columns and checking that they identify
# Records (as the engine's source_id.rs).

#' Set a Dataset's Source ID
#'
#' The Source ID is the column, or columns in order, that identify a Record
#' in its source system. Exports carry it, and [fz_import_labels()] names
#' Records by it. Columns with duplicated or blank values are still accepted;
#' the counts returned say what is wrong.
#'
#' @inheritParams fz_records
#' @param columns Column names, in order; `character()` clears the Source ID.
#' @return A list of counts: `duplicated_values` (distinct values on more
#'   than one Record) and `blank_rows` (Records with a part missing or blank).
#' @export
#' @example man-roxygen/ex-import.R
#' @examples
#' fz_set_source_id(p, "clinic", "patient_id")
#' fz_close_project(p)
fz_set_source_id <- function(p, dataset, columns) {
  check_project(p)
  id <- dataset_id(p, dataset)
  columns <- as.character(columns)
  check <- list(duplicated_values = 0, blank_rows = 0)
  if (length(columns) > 0) {
    if (anyDuplicated(columns)) fz_abort("DUPLICATE_COLUMN", "A column was named more than once.")
    known <- DBI::dbGetQuery(p$con, "SELECT name FROM dataset_columns WHERE dataset_id = ?", params = list(id))$name
    if (!all(columns %in% known)) fz_abort("COLUMN_NOT_FOUND", "That column is not in the dataset.")
    values <- sprintf("trim(CAST(%s AS VARCHAR))", sql_identifier(columns))
    all_filled <- paste(sprintf("coalesce(%s, '') <> ''", values), collapse = " AND ")
    check <- as.list(DBI::dbGetQuery(p$con, sprintf("SELECT
        (SELECT count(*) FROM (SELECT %s FROM %s WHERE %s GROUP BY ALL HAVING count(*) > 1)) AS duplicated_values,
        (SELECT count(*) FROM %s WHERE NOT (%s)) AS blank_rows",
      paste(values, collapse = ", "), raw_table(id), all_filled, raw_table(id), all_filled)))
  }
  # Written as serde_json writes a list of strings.
  DBI::dbExecute(p$con, "UPDATE datasets SET source_id_columns = ? WHERE id = ?",
    params = list(as.character(jsonlite::toJSON(columns)), id))
  check
}
