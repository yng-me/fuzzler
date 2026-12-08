# Exporting matching results (as the engine's export.rs): the Summary, Long,
# Wide, Pairs and Decisions tables, as data frames or as CSV, TSV or Parquet
# files each with a manifest beside it. The app's export options are taken
# at their defaults: prefixes a_ and b_, rows by group, Long carrying the
# Fields and Wide the source columns.

EXPORT_TABLES <- c("summary", "long", "wide", "pairs", "decisions")
EXPORT_DEFAULT <- c("long", "wide", "pairs", "decisions")

#' Export matching results
#'
#' The last run's results, as the app exports them:
#' * `summary`: one row of the run's and review's figures.
#' * `long`: a row per Record, with its Match group, its match status
#'   (`"matched"`, `"review"` or `"unmatched"`), the group's lowest Score, its
#'   Source ID and its Fields as imported.
#' * `wide`: a row per linked pair, both Records' source columns side by
#'   side, prefixed `a_` and `b_`.
#' * `pairs`: a row per kept pair, Review ones included, with its Verdict and
#'   each compared Field's level.
#' * `decisions`: every Verdict change, oldest first.
#'
#' `fz_results()` returns one table as a data frame. `fz_export()` writes
#' tables to `folder` as `<table>.<format>`, each with a
#' `<table>.manifest.json` recording what it was made from: settings and input
#' file hashes, never data values.
#'
#' @inheritParams fz_close_project
#' @param table,tables Which of `"summary"`, `"long"`, `"wide"`, `"pairs"`
#'   and `"decisions"`.
#' @param folder An existing folder to write into.
#' @param format `"csv"`, `"tsv"` or `"parquet"`.
#' @param replace Replace files already there.
#' @param protect_formulas For CSV and TSV, start with `'` each text value a
#'   spreadsheet would run as a formula.
#' @return `fz_results()`: a data frame. `fz_export()`: the paths written,
#'   invisibly.
#' @export
fz_results <- function(p, table) {
  check_project(p)
  table <- match.arg(table, EXPORT_TABLES)
  DBI::dbGetQuery(p$con, export_queries(p)[[table]])
}

#' @rdname fz_results
#' @export
fz_export <- function(p, folder, tables = EXPORT_DEFAULT, format = c("csv", "tsv", "parquet"),
                      replace = FALSE, protect_formulas = FALSE) {
  check_project(p)
  format <- match.arg(format)
  if (length(tables) == 0) fz_abort("NOTHING_TO_EXPORT", "Choose at least one table to export.")
  tables <- unique(vapply(tables, match.arg, "", EXPORT_TABLES))
  queries <- export_queries(p)
  folder <- normalizePath(folder, mustWork = TRUE)
  files <- file.path(folder, c(rbind(paste0(tables, ".", format), paste0(tables, ".manifest.json"))))
  if (!replace && any(file.exists(files))) {
    fz_abort("EXPORT_FILES_EXIST", "Export files already exist in that folder.")
  }
  options <- switch(format, csv = "HEADER", tsv = "HEADER, DELIMITER '\t'", parquet = "FORMAT parquet")
  manifest <- export_manifest(p, format)
  written <- character()
  # A COPY stopped part way leaves no files from this export behind.
  done <- FALSE
  on.exit(if (!done) unlink(written), add = TRUE)
  for (table in tables) {
    query <- queries[[table]]
    if (protect_formulas && format != "parquet") query <- formulas_protected(p, query)
    file <- file.path(folder, paste0(table, ".", format))
    written <- c(written, file)
    fz_message(sprintf("Writing %s.", table))
    DBI::dbExecute(p$con, sprintf("COPY (%s) TO %s (%s)", query, sql_string(enc2utf8(file)), options))
    manifest$file <- basename(file)
    path <- file.path(folder, paste0(table, ".manifest.json"))
    written <- c(written, path)
    writeLines(as.character(jsonlite::prettify(to_json(manifest), indent = 2)), path, useBytes = TRUE)
  }
  done <- TRUE
  invisible(written)
}

# The last run's Datasets in side order: (index from 0, id, name, its
# columns and Source ID columns).
export_sides <- function(p, datasets) {
  all <- fz_datasets(p)
  ids <- mapping_ids(datasets)
  lapply(seq_along(ids), function(i) {
    d <- all[all$id == ids[i], ]
    list(index = i - 1L, id = ids[i], name = d$name, columns = d$columns[[1]], source_id = d$source_id_columns[[1]])
  })
}

# Source columns joined with a space, as raw text; NULL when empty.
joined_sql <- function(source, alias = NULL) {
  if (length(source) == 0) return("NULL::VARCHAR")
  columns <- sprintf("CAST(%s%s AS VARCHAR)", if (is.null(alias)) "" else paste0(alias, "."), sql_identifier(unlist(source)))
  sprintf("nullif(concat_ws(' ', %s), '')", paste(columns, collapse = ", "))
}

# A Field's source columns in the Dataset on side `index`.
field_source <- function(field, index) unlist(if (index == 0) field$sourceA else field$sourceB)

# Each table's SQL, from the last run.
export_queries <- function(p) {
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(inputs)) fz_abort("MATCHING_NOT_RUN", "Run matching first.")
  mapping <- from_json(inputs)$cleaning
  fuzzy <- from_json(inputs)$fuzzy
  pairing <- run_pairing(p)
  sides <- export_sides(p, mapping$datasets)
  dedupe <- length(sides) == 1
  fields <- mapping$fields
  field_names <- vapply(fields, `[[`, "", "name")

  # Long's columns: one per Source ID column, A's first, then the Fields. A
  # Source ID column named as a Field becomes `<column>_source`, or
  # `_source_2` and on when that is taken.
  id_columns <- unique(unlist(lapply(sides, `[[`, "source_id")))
  taken <- function(name) tolower(name) %in% tolower(c(field_names, id_columns))
  header <- function(column) {
    if (!tolower(column) %in% tolower(field_names)) return(column)
    base <- paste0(column, "_source")
    candidates <- c(base, paste0(base, "_", 2:1000))
    candidates[!vapply(candidates, taken, TRUE)][1]
  }
  verdicts <- verdict_join(pairing)
  waiting <- sprintf("SELECT p.dataset_a, p.dataset_b, p.a, p.b FROM match_pairs p %s
             WHERE (p.band = 'review' AND v.verdict IS NULL) OR (v.verdict = 'uncertain')", verdicts)
  rows <- vapply(sides, function(side) {
    ids <- vapply(id_columns, function(column) {
      value <- if (column %in% side$source_id) sprintf("CAST(r.%s AS VARCHAR)", sql_identifier(column)) else "NULL::VARCHAR"
      sprintf(", %s AS %s", value, sql_identifier(header(column)))
    }, "")
    values <- vapply(fields, function(f) {
      sprintf(", %s AS %s", joined_sql(field_source(f, side$index)), sql_identifier(f$name))
    }, "")
    # Deduplicating, a Record can be either end of a pair.
    reviewed <- if (dedupe) sprintf("SELECT a FROM (%s) UNION SELECT b FROM (%s)", waiting, waiting)
      else if (side$index == 0) sprintf("SELECT a FROM (%s)", waiting)
      else sprintf("SELECT b FROM (%s)", waiting)
    sprintf("SELECT g.group_id, %d AS side, %s AS dataset, r.record_id,
                    CASE WHEN s.size > 1 THEN 'matched'
                         WHEN r.record_id IN (%s) THEN 'review'
                         ELSE 'unmatched' END AS match_status,
                    l.lowest_score
                    %s%s
             FROM %s r
             JOIN group_members g ON g.side = %d AND g.record_id = r.record_id
             JOIN group_sizes s ON s.group_id = g.group_id
             LEFT JOIN lowest l ON l.group_id = g.group_id",
      side$index, sql_string(side$name), reviewed, paste(ids, collapse = ""), paste(values, collapse = ""),
      raw_table(side$id), side$index)
  }, "")
  long <- sprintf("WITH group_sizes AS (SELECT group_id, count(*) AS size FROM group_members GROUP BY group_id),
          lowest AS (
              SELECT g.group_id, round(min(p.score), 1) AS lowest_score
              FROM match_pairs p JOIN group_members g ON g.side = 0 AND g.record_id = p.a
              WHERE p.linked GROUP BY g.group_id
          )
     SELECT * EXCLUDE (side) FROM (%s) ORDER BY group_id, side, record_id", paste(rows, collapse = " UNION ALL "))

  compared <- if (is.null(fuzzy)) character() else vapply(scored_fields(fuzzy, mapping), function(s) s$scoring$field, "")
  levels <- paste(sprintf(", p.levels[%d] AS %s", seq_along(compared), sql_identifier(paste0(compared, "_level"))), collapse = "")
  a <- sides[[1]]
  b <- sides[[length(sides)]]
  record_columns <- function(side, alias, prefix) {
    paste(sprintf(", %s.%s AS %s", alias, sql_identifier(side$columns), sql_identifier(paste0(prefix, side$columns))), collapse = "")
  }
  wide <- sprintf("SELECT g.group_id, array_to_string(p.rules, '; ') AS rules,
                    round(p.score, 1) AS score,
                    CASE p.band WHEN 'nonMatch' THEN 'non_match' ELSE p.band END AS band,
                    ra.record_id AS a_record_id%s,
                    rb.record_id AS b_record_id%s
             FROM (SELECT * FROM match_pairs WHERE linked) p
             JOIN %s ra ON ra.record_id = p.a
             JOIN %s rb ON rb.record_id = p.b
             JOIN group_members g ON g.side = 0 AND g.record_id = p.a
             ORDER BY g.group_id, p.a, p.b",
    record_columns(a, "ra", "a_"), record_columns(b, "rb", "b_"), raw_table(a$id), raw_table(b$id))
  pairs <- sprintf("SELECT g.group_id, %s AS a_dataset, p.a AS a_record_id,
                    %s AS b_dataset, p.b AS b_record_id,
                    nullif(array_to_string(p.rules, '; '), '') AS rules,
                    round(p.score, 1) AS score,
                    CASE p.band WHEN 'nonMatch' THEN 'non_match' ELSE p.band END AS band,
                    v.verdict, CASE WHEN v.verdict IS NOT NULL THEN v.decided_at END AS decided_at%s
             FROM match_pairs p
             %s
             JOIN group_members g ON g.side = 0 AND g.record_id = p.a
             ORDER BY g.group_id, p.a, p.b", sql_string(a$name), sql_string(b$name), levels, verdicts)
  decisions <- sprintf("SELECT action, decided_at, a AS a_record_id, b AS b_record_id, previous, verdict, undoes
             FROM decisions WHERE %s ORDER BY seq", decided_on(pairing))
  list(summary = summary_query(p), long = long, wide = wide, pairs = pairs, decisions = decisions)
}

# One row of the last run's and review's figures, as SQL.
summary_query <- function(p) {
  run <- fz_matching_summary(p)
  review <- fz_review_status(p)
  figures <- c(
    records = sum(vapply(run$records, function(s) as.numeric(s$records), 0)),
    matched_records = run$matchedRecords, unmatched_records = run$unmatchedRecords,
    groups = run$groups, largest_group = run$largestGroup,
    match_pairs = run$bands$matched, review_pairs = run$bands$review, non_match_pairs = run$bands$nonMatch,
    to_review = review$to_review, matched_verdicts = review$matched,
    unmatched_verdicts = review$unmatched, uncertain_verdicts = review$uncertain)
  paste("SELECT", paste(sprintf("%s::UBIGINT AS %s", format(figures, scientific = FALSE, trim = TRUE), names(figures)), collapse = ", "))
}

# `query` with each text value a spreadsheet would run as a formula given a leading '.
formulas_protected <- function(p, query) {
  columns <- DBI::dbGetQuery(p$con, paste("DESCRIBE", query))
  select <- ifelse(columns$column_type == "VARCHAR",
    sprintf("CASE WHEN left(%s, 1) IN ('=', '+', '-', '@', chr(9), chr(13)) THEN '''' || %s ELSE %s END AS %s",
      sql_identifier(columns$column_name), sql_identifier(columns$column_name),
      sql_identifier(columns$column_name), sql_identifier(columns$column_name)),
    sql_identifier(columns$column_name))
  sprintf("SELECT %s FROM (%s)", paste(select, collapse = ", "), query)
}

# What an export is made from, as the engine's Manifest: settings, input
# file hashes and counts, never data values.
export_manifest <- function(p, format) {
  inputs <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))
  datasets <- fz_datasets(p)
  ids <- mapping_ids(inputs$cleaning$datasets)
  counts <- DBI::dbGetQuery(p$con, "SELECT (SELECT count(*) FROM group_members) AS records,
      (SELECT count(*) FROM match_pairs) AS pairs, (SELECT count(DISTINCT group_id) FROM group_members) AS groups")
  list(
    fuzzleVersion = paste("fuzzler", as.character(utils::packageVersion("fuzzler"))),
    exportedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    file = "",
    format = format,
    encrypted = FALSE,
    mode = inputs$cleaning$datasets$mode,
    inputs = lapply(ids, function(id) {
      d <- datasets[datasets$id == id, ]
      list(dataset = d$name, path = d$source_path, sizeBytes = d$source_size, sha256 = d$source_sha256, records = d$row_count)
    }),
    fields = inputs$cleaning$fields,
    exactRules = inputs$rules,
    matchSettings = inputs$settings,
    fuzzySettings = inputs$fuzzy,
    counts = as.list(counts)
  )
}
