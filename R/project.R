# Project files open in this session. DuckDB's file lock only stops other
# processes, so without this two handles here could write one file.
open_projects <- new.env(parent = emptyenv())

#' Create, open and close a Project
#'
#' A Project is one `.fuzzle` file holding the imported Datasets, matching
#' configuration, results and review decisions for a single matching job. It
#' is the same file the Fuzzle desktop app opens.
#'
#' `fz_create_project()` adds the `.fuzzle` extension when `path` lacks it and
#' refuses a file that already exists. `fz_open_project()` opens a Project the
#' app or this package made; it refuses Sealed and Locked projects, Panel
#' projects, and projects from another version of Fuzzle.
#'
#' @param path Path to the `.fuzzle` file.
#' @param threads Threads DuckDB may use; `NULL` lets DuckDB decide.
#' @param memory_limit Memory DuckDB may use, such as `"4GB"`; `NULL` lets
#'   DuckDB decide.
#' @return A `fuzzle_project` handle, passed as the first argument to every
#'   other `fz_` function. `fz_close_project()` returns `NULL` invisibly.
#' @export
#' @examples
#' path <- tempfile(fileext = ".fuzzle")
#' p <- fz_create_project(path)
#' fz_project_about(p)
#' fz_close_project(p)
fz_create_project <- function(path, threads = NULL, memory_limit = NULL) {
  path <- with_fuzzle_extension(path)
  if (file.exists(path)) {
    fz_abort("PROJECT_EXISTS", sprintf("'%s' already exists; open it with fz_open_project().", path))
  }
  p <- connect(path, threads, memory_limit)
  ok <- FALSE
  on.exit(if (!ok) fz_close_project(p))
  in_transaction(p, {
    for (statement in schema_statements()) DBI::dbExecute(p$con, statement)
    DBI::dbExecute(p$con, "INSERT INTO schema_version VALUES (?)", params = list(SCHEMA_VERSION))
  })
  ok <- TRUE
  p
}

#' @rdname fz_create_project
#' @export
fz_open_project <- function(path, threads = NULL, memory_limit = NULL) {
  # DuckDB would create a missing file, so check first.
  if (!file.exists(path) || dir.exists(path)) {
    fz_abort("PROJECT_NOT_FOUND", sprintf("No project at '%s'.", path))
  }
  check_not_open(path)
  # Windows won't let R read a file another program holds open; DuckDB then says why.
  first <- tryCatch(readBin(path, "raw", 1L), error = function(e) raw())
  # A database's first byte is part of its checksum, so it can be `{` too: a
  # Sealed or Locked project's file is also JSON (sealed_project.rs).
  if (identical(first, charToRaw("{")) && is_json_file(path)) {
    fz_abort("PROJECT_SEALED_OR_LOCKED", sprintf(
      "'%s' is a Sealed or Locked project; open it in the Fuzzle app.", path
    ))
  }
  p <- tryCatch(
    connect(path, threads, memory_limit),
    error = function(e) {
      if (inherits(e, "fuzzler_error")) stop(e)
      fz_abort("NOT_A_FUZZLE_PROJECT", sprintf("'%s' is not a Fuzzle project.", path))
    }
  )
  ok <- FALSE
  on.exit(if (!ok) fz_close_project(p))
  has_version <- query_value(p$con, "SELECT count(*) > 0 FROM duckdb_tables()
    WHERE schema_name = 'main' AND table_name = 'schema_version'")
  if (!has_version) {
    fz_abort("NOT_A_FUZZLE_PROJECT", sprintf("'%s' is not a Fuzzle project.", path))
  }
  version <- query_value(p$con, "SELECT version FROM schema_version")
  if (version > SCHEMA_VERSION) {
    fz_abort("PROJECT_TOO_NEW", "This project was saved by a newer Fuzzle; update the fuzzle package.")
  }
  # shortcut: no schema upgrades, as agreed for v1; port project.rs UPGRADES if old files turn up.
  if (version < SCHEMA_VERSION) {
    fz_abort("PROJECT_TOO_OLD", "This project was saved by an older Fuzzle; open it once in the Fuzzle app to upgrade it.")
  }
  mapping <- query_value(p$con, "SELECT mapping FROM mapping")
  if (!is.na(mapping) && identical(jsonlite::fromJSON(mapping)$datasets$mode, "panel")) {
    fz_abort("PANEL_NOT_SUPPORTED", "Panel projects are not supported yet; open this one in the Fuzzle app.")
  }
  ok <- TRUE
  p
}

#' @rdname fz_create_project
#' @param p A `fuzzle_project` from `fz_create_project()` or `fz_open_project()`.
#' @export
fz_close_project <- function(p) {
  check_project(p)
  if (isTRUE(p$open)) {
    DBI::dbDisconnect(p$con)
    duckdb::duckdb_shutdown(p$drv)
    rm(list = p$path, envir = open_projects)
    p$open <- FALSE
  }
  invisible(NULL)
}

#' A Project's title and description
#'
#' Until a title is saved, a Project is titled after its file's name and has
#' no description. Renaming a Project leaves its file's name alone.
#'
#' @inheritParams fz_close_project
#' @param title The new title; outer spaces are dropped, and it may not be blank.
#' @param description The new description, kept as written.
#' @return `fz_project_about()`: a list with `title` and `description`.
#'   `fz_save_project_about()`: `p`, invisibly.
#' @export
fz_project_about <- function(p) {
  check_project(p)
  about <- DBI::dbGetQuery(p$con, "SELECT title, description FROM about")
  if (nrow(about) > 0) return(as.list(about[1, ]))
  list(title = sub("\\.[^.]*$", "", basename(p$path)), description = "")
}

#' @rdname fz_project_about
#' @export
fz_save_project_about <- function(p, title, description = "") {
  check_project(p)
  title <- trimws(title)
  if (!nzchar(title)) fz_abort("PROJECT_TITLE_BLANK", "A project's title cannot be blank.")
  in_transaction(p, {
    DBI::dbExecute(p$con, "DELETE FROM about")
    DBI::dbExecute(p$con, "INSERT INTO about (title, description) VALUES (?, ?)",
      params = list(title, description))
  })
  invisible(p)
}

#' @export
print.fuzzle_project <- function(x, ...) {
  if (!isTRUE(x$open)) {
    cat("<fuzzle project (closed)>", x$path, "\n")
    return(invisible(x))
  }
  datasets <- DBI::dbGetQuery(x$con, "SELECT name, row_count FROM datasets ORDER BY id")
  cat("<fuzzle project>", fz_project_about(x)$title, "\n")
  cat(" ", x$path, "\n")
  for (i in seq_len(nrow(datasets))) {
    cat(sprintf("  dataset %s: %s records\n", datasets$name[i], format(datasets$row_count[i], big.mark = ",")))
  }
  invisible(x)
}

# Opens `path` without DuckDB's automatic extension downloads, so nothing
# reaches the network unless the user asks it to.
# The project's key in `open_projects`; fails if it is already open here.
check_not_open <- function(path) {
  key <- canonical_key(path)
  if (exists(key, envir = open_projects)) {
    fz_abort("PROJECT_LOCKED", sprintf("'%s' is already open in this session.", path))
  }
  key
}

connect <- function(path, threads, memory_limit) {
  key <- check_not_open(path)
  config <- list(
    autoload_known_extensions = "false",
    autoinstall_known_extensions = "false",
    # The app's DuckDB (1.5) cannot read files written in a newer storage format.
    storage_compatibility_version = "v1.5.0"
  )
  if (!is.null(threads)) config$threads <- as.character(threads)
  if (!is.null(memory_limit)) config$memory_limit <- memory_limit
  # shortcut: extensions live in a per-session directory; give them a lasting home with fz_install_extension().
  drv <- duckdb::duckdb(key, config = config, shared_home = FALSE)
  con <- tryCatch(DBI::dbConnect(drv), error = function(e) {
    duckdb::duckdb_shutdown(drv)
    stop(e)
  })
  DBI::dbExecute(con, SOUNDEX_MACRO)
  DBI::dbExecute(con, DOUBLE_METAPHONE_MACRO)
  assign(key, TRUE, envir = open_projects)
  p <- new.env(parent = emptyenv())
  p$con <- con
  p$drv <- drv
  p$path <- key
  p$open <- TRUE
  class(p) <- "fuzzle_project"
  p
}

check_project <- function(p) {
  if (!inherits(p, "fuzzle_project")) {
    fz_abort("NOT_A_PROJECT", "`p` must be a project from fz_create_project() or fz_open_project().")
  }
  if (!isTRUE(p$open)) fz_abort("PROJECT_CLOSED", "This project has been closed.")
  invisible(p)
}

# Resolves the parent folder, so the key works before the file exists and two
# spellings of one path give the same key.
is_json_file <- function(path) {
  isTRUE(tryCatch(is.list(jsonlite::fromJSON(path, simplifyVector = FALSE)), error = function(e) FALSE))
}

canonical_key <- function(path) {
  file.path(normalizePath(dirname(path), mustWork = TRUE), basename(path))
}

with_fuzzle_extension <- function(path) {
  if (grepl("\\.fuzzle$", path)) path else paste0(path, ".fuzzle")
}

schema_statements <- function() {
  # Comments hold semicolons; the schema has no string literals with `--`.
  statements <- trimws(strsplit(gsub("--[^\n]*", "", SCHEMA), ";", fixed = TRUE)[[1]])
  statements[nzchar(statements)]
}
