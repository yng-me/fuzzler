# Importing files as Datasets, as the engine's csv.rs, parquet.rs and dataset.rs.

PREVIEW_ROWS <- 100L
ENCODING_SAMPLE_BYTES <- 64L * 1024L
FILE_ORDER_COLUMN <- "file_row_number"
IMPORT_KEY <- "fuzzle_import"

#' Import a CSV or TSV file
#'
#' Copies a delimited text file into the Project as a new Dataset. Every
#' column is read as text, and Records are numbered from 1 in file order. The
#' delimiter, header and encoding are detected unless given.
#' `fz_preview_csv()` shows how the file would be read, without importing it.
#'
#' @inheritParams fz_close_project
#' @param path Path to the file.
#' @param name The new Dataset's name; by default the file's name, or the next
#'   free `<name>_<n>` when that is taken. Names are compared ignoring case.
#' @param delimiter,header,encoding How to read the file; `NULL` detects it.
#'   `encoding` is one of `"utf-8"`, `"utf-16"` or `"latin-1"`.
#' @param columns Column names to keep, in any order; `NULL` keeps them all.
#' @return `fz_import_csv()`: `p`, invisibly. `fz_preview_csv()`: a list with
#'   the suggested `name`, the `format` it would be read with, and its first
#'   100 `rows` as a data frame.
#' @export
#' @examples
#' csv <- tempfile(fileext = ".csv")
#' writeLines(c("id,name", "1,Ada", "2,Alan"), csv)
#' p <- fz_create_project(tempfile())
#' fz_preview_csv(p, csv)$format
#' fz_import_csv(p, csv, name = "people")
#' fz_records(p, "people")
#' fz_close_project(p)
fz_import_csv <- function(p, path, name = NULL, delimiter = NULL, header = NULL,
                          encoding = NULL, columns = NULL) {
  check_project(p)
  reader <- csv_reader(p, path, delimiter, header, encoding)
  load <- list(
    select = paste("SELECT * FROM", read_csv_call(reader)),
    numbered_by_rowid = TRUE,
    origin = list(kind = "csv", format = reader$format)
  )
  import_dataset(p, path, name %||% suggest_dataset_name(p, path)$name, load, columns)
}

#' @rdname fz_import_csv
#' @export
fz_preview_csv <- function(p, path, delimiter = NULL, header = NULL, encoding = NULL) {
  check_project(p)
  reader <- csv_reader(p, path, delimiter, header, encoding)
  rows <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM %s LIMIT %d", read_csv_call(reader), PREVIEW_ROWS))
  list(name = suggest_dataset_name(p, path), format = reader$format, rows = rows)
}

#' Import a Parquet file
#'
#' Copies a Parquet file into the Project as a new Dataset. Columns keep their
#' Parquet types, and Records are numbered from 1 in file order.
#'
#' @inheritParams fz_import_csv
#' @param key The key an encrypted file was written with (16, 24 or 32 bytes,
#'   or base64 of those); ignored for a plain file.
#' @return `fz_import_parquet()`: `p`, invisibly. `fz_preview_parquet()`: a
#'   list with the suggested `name` and the first 100 `rows`.
#' @export
#' @examples
#' p <- fz_create_project(tempfile(fileext = ".fuzzle"))
#' parquet <- tempfile(fileext = ".parquet")
#' DBI::dbExecute(p$con, sprintf(
#'   "COPY (SELECT 1 AS id, 'Ada' AS name) TO '%s' (FORMAT parquet)", parquet))
#' fz_preview_parquet(p, parquet)$rows
#' fz_import_parquet(p, parquet, name = "people")
#' fz_records(p, "people")
#' fz_close_project(p)
fz_import_parquet <- function(p, path, name = NULL, columns = NULL, key = NULL) {
  check_project(p)
  reader <- parquet_reader(p, path, key)
  load <- list(
    select = sprintf("SELECT %s, %s FROM read_parquet(%s, file_row_number = true%s)",
      FILE_ORDER_COLUMN, parquet_select_list(reader), sql_path(path), reader$options),
    numbered_by_rowid = FALSE,
    helper_column = FILE_ORDER_COLUMN,
    origin = list(kind = "parquet", encrypted = reader$encrypted)
  )
  import_dataset(p, path, name %||% suggest_dataset_name(p, path)$name, load, columns)
}

#' @rdname fz_import_parquet
#' @export
fz_preview_parquet <- function(p, path, key = NULL) {
  check_project(p)
  reader <- parquet_reader(p, path, key)
  rows <- with_key_errors(DBI::dbGetQuery(p$con, sprintf(
    "SELECT %s FROM read_parquet(%s%s) LIMIT %d",
    parquet_select_list(reader), sql_path(path), reader$options, PREVIEW_ROWS
  )))
  list(name = suggest_dataset_name(p, path), rows = rows)
}

#' Datasets and their Records
#'
#' `fz_datasets()` lists the Project's Datasets in import order.
#' `fz_records()` returns a Dataset's Records in Record ID order; with
#' `search`, only those holding it in any column (ignoring case) or having it
#' as their Record ID.
#'
#' @inheritParams fz_close_project
#' @param dataset A Dataset's name or ID.
#' @param search Text to look for; `NULL` returns every Record.
#' @param n The most Records to return.
#' @return A data frame. `fz_datasets()` has one row per Dataset, with its
#'   `kind` of source and list columns `columns` and `source_id_columns`.
#'   `fz_records()` has `record_id` and then the Dataset's columns.
#' @export
#' @example man-roxygen/ex-import.R
#' @examples
#' fz_datasets(p)[, c("id", "name", "row_count")]
#' fz_records(p, "clinic", search = "amira")
#' fz_close_project(p)
fz_datasets <- function(p) {
  check_project(p)
  d <- DBI::dbGetQuery(p$con, "SELECT d.id, d.name, o.origin, d.row_count, d.source_path,
      d.source_size, d.source_sha256, d.source_id_columns
    FROM datasets d LEFT JOIN dataset_origins o ON o.dataset_id = d.id ORDER BY d.id")
  columns <- DBI::dbGetQuery(p$con,
    "SELECT dataset_id, name FROM dataset_columns ORDER BY dataset_id, position")
  data.frame(
    id = d$id,
    name = d$name,
    kind = vapply(seq_len(nrow(d)), function(i) source_kind(d$origin[i], d$source_path[i]), ""),
    row_count = d$row_count,
    columns = I(unname(lapply(d$id, function(id) columns$name[columns$dataset_id == id]))),
    source_id_columns = I(lapply(d$source_id_columns, function(x) as.character(jsonlite::fromJSON(x)))),
    source_path = d$source_path,
    source_size = d$source_size,
    source_sha256 = d$source_sha256,
    stringsAsFactors = FALSE
  )
}

#' @rdname fz_datasets
#' @export
fz_records <- function(p, dataset, search = NULL, n = Inf) {
  check_project(p)
  table <- raw_table(dataset_id(p, dataset))
  found <- record_search(p, table, search)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  DBI::dbGetQuery(p$con, sprintf(
    "SELECT record_id, * EXCLUDE (record_id) FROM %s WHERE %s ORDER BY record_id%s", table, found, limit
  ))
}

# The ID of `dataset`, given by name (ignoring case) or ID.
dataset_id <- function(p, dataset) {
  ids <- DBI::dbGetQuery(p$con, "SELECT id, name FROM datasets")
  hit <- if (is.numeric(dataset)) ids$id == dataset else tolower(ids$name) == tolower(dataset)
  if (length(dataset) != 1 || !any(hit)) {
    fz_abort("DATASET_NOT_FOUND", sprintf("No dataset '%s' in this project.", format(dataset)))
  }
  ids$id[hit][1]
}

raw_table <- function(id) sprintf("ds_%d_raw", as.integer(id))

# A condition on a raw table for `search`: any column holding it, ignoring
# case, or a Record ID equal to it.
record_search <- function(p, table, search) {
  text <- trimws(search %||% "")
  if (!nzchar(text)) return("true")
  needle <- sql_string(tolower(text))
  columns <- setdiff(DBI::dbListFields(p$con, table), "record_id")
  tests <- c(
    sprintf("record_id = TRY_CAST(%s AS BIGINT)", needle),
    sprintf("contains(lower(CAST(%s AS VARCHAR)), %s)", sql_identifier(columns), needle)
  )
  paste0("(", paste(tests, collapse = " OR "), ")")
}

# Copies `load` into the project as Dataset `name`, keeping only `columns`
# when given; adds nothing if it fails.
import_dataset <- function(p, path, name, load, columns) {
  started <- proc.time()[["elapsed"]]
  select <- chosen_select(p, load, columns)
  if (query_value(p$con, "SELECT count(*) > 0 FROM datasets WHERE lower(name) = lower(?)", list(name))) {
    fz_abort("DATASET_NAME_TAKEN", sprintf("A dataset named '%s' is already in this project.", name))
  }
  source_path <- normalizePath(path, mustWork = TRUE)
  sha256 <- query_value(p$con, "SELECT sha256(content) FROM read_blob(?)", list(source_path))
  id <- query_value(p$con, "SELECT nextval('dataset_id_seq')")
  table <- raw_table(id)
  # Other sources are read into the table first and committed, so that its
  # rowids are real and in read order (inside a transaction they are offset).
  if (load$numbered_by_rowid) {
    DBI::dbExecute(p$con, sprintf("CREATE TABLE %s AS %s", table, select))
  }
  saved <- tryCatch({
    in_transaction(p, {
      if (load$numbered_by_rowid) {
        DBI::dbExecute(p$con, sprintf("ALTER TABLE %s ADD COLUMN record_id BIGINT", table))
        DBI::dbExecute(p$con, sprintf("UPDATE %s SET record_id = rowid + 1", table))
      } else {
        with_key_errors(DBI::dbExecute(p$con, sprintf(
          "CREATE TABLE %s AS SELECT %s + 1 AS record_id, * EXCLUDE (%s) FROM (%s)",
          table, FILE_ORDER_COLUMN, FILE_ORDER_COLUMN, select
        )))
      }
      row_count <- query_value(p$con, sprintf("SELECT count(*) FROM %s", table))
      DBI::dbExecute(p$con, "INSERT INTO datasets (id, name, row_count, source_path, source_size, source_sha256)
        VALUES (?, ?, ?, ?, ?, ?)",
        params = list(id, name, row_count, source_path, file.size(source_path), sha256))
      DBI::dbExecute(p$con, "INSERT INTO dataset_origins (dataset_id, origin) VALUES (?, ?)",
        params = list(id, to_json(load$origin)))
      if (!is.null(columns)) {
        kept <- intersect(setdiff(DBI::dbListFields(p$con, table), "record_id"), columns)
        DBI::dbExecute(p$con, "INSERT INTO dataset_choices (dataset_id, columns) VALUES (?, ?)",
          params = list(id, to_json(I(kept))))
      }
      DBI::dbExecute(p$con, "INSERT INTO dataset_columns (dataset_id, position, name, data_type)
        SELECT ?, row_number() OVER (ORDER BY column_index), column_name, data_type
        FROM duckdb_columns()
        WHERE schema_name = 'main' AND table_name = ? AND column_name <> 'record_id'",
        params = list(id, table))
    })
    TRUE
  }, error = function(e) e)
  if (!isTRUE(saved)) {
    if (load$numbered_by_rowid) DBI::dbExecute(p$con, sprintf("DROP TABLE IF EXISTS %s", table))
    stop(saved)
  }
  took <- round((proc.time()[["elapsed"]] - started) * 1000)
  DBI::dbExecute(p$con, "INSERT INTO dataset_timings (dataset_id, import_ms) VALUES (?, ?)
    ON CONFLICT (dataset_id) DO UPDATE SET import_ms = excluded.import_ms, profile_ms = NULL",
    params = list(id, took))
  fz_message(sprintf("Imported '%s': %s records.", name, format(row_count_of(p, id), big.mark = ",")))
  invisible(p)
}

row_count_of <- function(p, id) query_value(p$con, "SELECT row_count FROM datasets WHERE id = ?", list(id))

# `load$select` keeping only `columns` (and its helper column), in source
# order; fails naming any chosen column the source lacks.
chosen_select <- function(p, load, columns) {
  if (is.null(columns)) return(load$select)
  present <- DBI::dbGetQuery(p$con, paste("DESCRIBE", load$select))$column_name
  missing <- setdiff(columns, present)
  if (length(missing) > 0) {
    fz_abort("COLUMNS_MISSING", paste("The source has no column", paste(sQuote(missing, FALSE), collapse = ", ")))
  }
  kept <- present[present %in% columns | present %in% load$helper_column]
  sprintf("SELECT %s FROM (%s)", paste(sql_identifier(kept), collapse = ", "), load$select)
}

# A free name for a dataset imported from `path`, ignoring case.
suggest_dataset_name <- function(p, path) {
  wanted <- sub("\\.[^.]*$", "", basename(path))
  if (!nzchar(wanted)) wanted <- "dataset"
  taken <- tolower(DBI::dbGetQuery(p$con, "SELECT name FROM datasets")$name)
  clashes <- tolower(wanted) %in% taken
  name <- wanted
  n <- 2L
  while (tolower(name) %in% taken) {
    name <- paste0(wanted, "_", n)
    n <- n + 1L
  }
  list(name = name, clashes_with = if (clashes) wanted else NULL)
}

# --- CSV -------------------------------------------------------------------

csv_reader <- function(p, path, delimiter, header, encoding) {
  if (!file.exists(path)) fz_abort("FILE_NOT_FOUND", sprintf("No file at '%s'.", path))
  encoding <- encoding %||% detect_encoding(path)
  encoding <- match.arg(encoding, c("utf-8", "utf-16", "latin-1"))
  sniffed <- DBI::dbGetQuery(p$con, sprintf(
    "SELECT Delimiter, HasHeader FROM sniff_csv(%s, encoding = %s)", sql_path(path), sql_string(encoding)
  ))
  format <- list(
    delimiter = delimiter %||% sniffed$Delimiter,
    hasHeader = header %||% sniffed$HasHeader,
    encoding = encoding
  )
  first <- DBI::dbGetQuery(p$con, sprintf(
    "SELECT * FROM read_csv(%s, header = false, all_varchar = true, delim = %s, encoding = %s) LIMIT 1",
    sql_path(path), sql_string(format$delimiter), sql_string(encoding)
  ))
  columns <- if (nrow(first) == 0) character() else if (format$hasHeader) {
    unique_column_names(unlist(first[1, ], use.names = FALSE))
  } else {
    paste0("column_", seq_along(first))
  }
  list(path = path, format = format, columns = columns)
}

read_csv_call <- function(reader) {
  sprintf("read_csv(%s, header = %s, all_varchar = true, delim = %s, encoding = %s, names = %s)",
    sql_path(reader$path), tolower(reader$format$hasHeader), sql_string(reader$format$delimiter),
    sql_string(reader$format$encoding), sql_list(reader$columns))
}

# UTF-8 if the start of the file is valid UTF-8 (allowing a character cut
# off at the end of the sample), otherwise Latin-1, which accepts any bytes.
detect_encoding <- function(path) {
  bytes <- readBin(path, "raw", ENCODING_SAMPLE_BYTES)
  bytes[bytes == as.raw(0)] <- as.raw(1)
  for (cut in 0:3) {
    if (cut >= length(bytes) && cut > 0) break
    if (validUTF8(rawToChar(bytes[seq_len(length(bytes) - cut)]))) return("utf-8")
  }
  "latin-1"
}

# Header cells as usable column names: an empty cell becomes
# `column_<position>`, and a repeated name gets a suffix (`name`, `name_2`).
# DuckDB compares names without case, and `record_id` is Fuzzle's own column.
unique_column_names <- function(header) {
  header <- trimws(ifelse(is.na(header), "", header))
  wanted <- ifelse(nzchar(header), header, paste0("column_", seq_along(header)))
  taken <- "record_id"
  out <- character(length(wanted))
  for (i in seq_along(wanted)) {
    candidate <- wanted[i]
    suffix <- 2L
    while (tolower(candidate) %in% taken) {
      candidate <- paste0(wanted[i], "_", suffix)
      suffix <- suffix + 1L
    }
    taken <- c(taken, tolower(candidate))
    out[i] <- candidate
  }
  out
}

# --- Parquet ---------------------------------------------------------------

parquet_reader <- function(p, path, key) {
  if (!file.exists(path)) fz_abort("FILE_NOT_FOUND", sprintf("No file at '%s'.", path))
  key_option <- sprintf(", encryption_config = {footer_key: %s}", sql_string(IMPORT_KEY))
  describe <- function(options) with_key_errors(DBI::dbGetQuery(p$con, sprintf(
    "DESCRIBE SELECT * FROM read_parquet(%s%s)", sql_path(path), options
  ))$column_name)
  encrypted <- FALSE
  if (is.null(key)) {
    names <- describe("")
  } else {
    tryCatch(
      DBI::dbExecute(p$con, sprintf("PRAGMA add_parquet_key(%s, %s)", sql_string(IMPORT_KEY), sql_string(key))),
      error = function(e) {
        if (grepl("Invalid AES key", conditionMessage(e))) fz_abort("PARQUET_KEY_INVALID", "That is not a valid Parquet key.")
        stop(e)
      }
    )
    # A key given for a file that is not encrypted is simply not needed.
    names <- tryCatch(describe(key_option), error = function(e) {
      if (grepl("is not encrypted", conditionMessage(e))) NULL else stop(e)
    })
    encrypted <- !is.null(names)
    if (!encrypted) names <- describe("")
  }
  list(
    file_names = names,
    # Parquet names are already unique, but may clash with `record_id`.
    names = unique_column_names(names),
    encrypted = encrypted,
    options = if (encrypted) key_option else ""
  )
}

parquet_select_list <- function(reader) {
  paste(sql_identifier(reader$file_names), "AS", sql_identifier(reader$names), collapse = ", ")
}

# Turns DuckDB's errors about encryption into Fuzzle's.
with_key_errors <- function(code) {
  tryCatch(code, error = function(e) {
    text <- conditionMessage(e)
    if (grepl("is encrypted, but", text)) fz_abort("PARQUET_KEY_NEEDED", "This Parquet file is encrypted; give its key.")
    if (grepl("AES tag differs", text)) fz_abort("PARQUET_KEY_WRONG", "That key does not open this Parquet file.")
    stop(e)
  })
}

# --- Source kinds ----------------------------------------------------------

source_kind <- function(origin, path) {
  if (is.na(origin)) return(guessed_kind(path))
  origin <- jsonlite::fromJSON(origin)
  switch(origin$kind,
    csv = if (identical(origin$format$delimiter, "\t")) "tsv" else "csv",
    database = origin$source$kind,
    origin$kind
  )
}

# The kind of a dataset imported before origins were kept, from its path.
guessed_kind <- function(path) {
  lower <- tolower(path)
  prefixes <- c(`sqlite:` = "sqlite", `duckdb:` = "duckdb", `ducklake:` = "ducklake",
    `postgres://` = "postgres", `mysql://` = "mysql")
  for (prefix in names(prefixes)) if (startsWith(lower, prefix)) return(prefixes[[prefix]])
  switch(tools::file_ext(lower), parquet = "parquet", xlsx = "excel", tsv = , tab = "tsv", "csv")
}

#' Import a data frame
#'
#' Copies a data frame into the Project as a new Dataset, through a temporary
#' Parquet file, so it is kept as a Parquet import is: columns keep their
#' types (factors become text), and Records are numbered from 1 in row order.
#'
#' @inheritParams fz_import_csv
#' @param data A data frame.
#' @param name The new Dataset's name.
#' @return `p`, invisibly.
#' @export
#' @examples
#' p <- fz_create_project(tempfile())
#' fz_import_data_frame(p, data.frame(id = 1:2, name = c("Ada", "Alan")), "people")
#' fz_records(p, "people")
#' fz_close_project(p)
fz_import_data_frame <- function(p, data, name, columns = NULL) {
  check_project(p)
  if (!is.data.frame(data)) fz_abort("NOT_A_DATA_FRAME", "`data` must be a data frame.")
  if (!is.character(name) || length(name) != 1 || !nzchar(trimws(name))) {
    fz_abort("INVALID_NAME", "`name` must be one non-empty string.")
  }
  data[] <- lapply(data, function(x) if (is.factor(x)) as.character(x) else x)
  folder <- tempfile("fuzzler")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  path <- file.path(folder, "data.parquet")
  view <- "fuzzler_import_data"
  duckdb::duckdb_register(p$con, view, data)
  on.exit(duckdb::duckdb_unregister(p$con, view), add = TRUE)
  DBI::dbExecute(p$con, sprintf("COPY (SELECT * FROM %s) TO %s (FORMAT parquet)", view, sql_string(path)))
  fz_import_parquet(p, path, name, columns)
}
