# SQL literals for statements that can't take parameters, such as table
# functions and DDL (as the engine's sql.rs).

sql_string <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

sql_identifier <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')

sql_list <- function(x) paste0("[", paste(sql_string(x), collapse = ", "), "]")

sql_path <- function(path) sql_string(enc2utf8(normalizePath(path, mustWork = TRUE)))

# One-cell query result.
query_value <- function(con, sql, params = NULL) {
  DBI::dbGetQuery(con, sql, params = params)[[1]][1]
}

# Runs `code` in a transaction, rolling back if it fails or is interrupted.
in_transaction <- function(p, code) {
  DBI::dbWithTransaction(p$con, code)
}

# A Fuzzle error: classed by its engine code, so callers can catch one kind.
fz_abort <- function(code, message, call = sys.call(-1)) {
  stop(structure(
    class = c(paste0("fuzzler_", tolower(code)), "fuzzler_error", "error", "condition"),
    list(message = message, call = call, code = code)
  ))
}
