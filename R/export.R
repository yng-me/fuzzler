# Exporting matching results (as the engine's export.rs): the Summary, Long,
# Wide, Pairs and Decisions tables, as data frames or as CSV, TSV or Parquet
# files each with a manifest beside it. The app's export options are taken
# at their defaults: prefixes a_ and b_, rows by group, Long carrying the
# Fields and Wide the source columns.

EXPORT_TABLES <- c("summary", "long", "wide", "pairs", "decisions", "id_changes", "household_events")

# Panel IDs are numbers unless brought in: numbers in order, then the rest.
BY_PANEL_ID <- "TRY_CAST(panel_id AS BIGINT) NULLS LAST, panel_id"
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
#' A Panel's tables differ: `long` names each Record by Panel ID and Wave,
#' its status `"followed"`, `"review"` or `"single"`; `wide` has a row per
#' Panel member with each Wave's Record beside the others, prefixed `w1_`,
#' `w2_` and on; `pairs` and `decisions` name the Dataset and Wave of both
#' ends. Two tables are a Panel's only: `id_changes`, every change of a
#' Record's Panel ID, and `household_events`.
#'
#' `fz_results()` returns one table as a data frame. `fz_export()` writes
#' tables to `folder` as `<table>.<format>`, each with a
#' `<table>.manifest.json` recording what it was made from: settings and input
#' file hashes, never data values.
#'
#' @inheritParams fz_close_project
#' @param table,tables Which of `"summary"`, `"long"`, `"wide"`, `"pairs"`,
#'   `"decisions"`, and for a Panel `"id_changes"` and `"household_events"`.
#' @param folder An existing folder to write into.
#' @param format `"csv"`, `"tsv"` or `"parquet"`.
#' @param replace Replace files already there.
#' @param protect_formulas For CSV and TSV, start with `'` each text value a
#'   spreadsheet would run as a formula.
#' @return `fz_results()`: a data frame. `fz_export()`: the paths written,
#'   invisibly.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' head(fz_results(p, "long"))
#' folder <- tempfile()
#' dir.create(folder)
#' fz_export(p, folder, tables = c("summary", "pairs"))
#' list.files(folder)
#' fz_close_project(p)
fz_results <- function(p, table) {
  check_project(p)
  table <- match.arg(table, EXPORT_TABLES)
  panel_only(p, table)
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
  panel_only(p, tables)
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
    writeBin(charToRaw(jsonlite::prettify(to_json(manifest), indent = 2)), path)
  }
  done <- TRUE
  invisible(written)
}

# Refuses a Panel's own tables when the last run was not a Panel.
panel_only <- function(p, tables) {
  if (is_panel(run_datasets(p))) return()
  if ("id_changes" %in% tables) fz_abort("ID_CHANGES_NEED_A_PANEL", "Panel ID changes are a Panel's only.")
  if ("household_events" %in% tables) fz_abort("HOUSEHOLD_EVENTS_NEED_A_PANEL", "Household events are a Panel's only.")
}

# The last run's Datasets in side order: (index from 0, id, name, its
# columns and Source ID columns).
export_sides <- function(p, datasets) {
  all <- fz_datasets(p)
  ids <- dataset_ids(datasets)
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

# SQL for the name of the Dataset whose ID is in `column`.
dataset_name_sql <- function(sides, column) {
  sprintf("(CASE %s%s END)", column, paste(vapply(sides, function(s) sprintf(" WHEN %s THEN %s", s$id, sql_string(s$name)), ""), collapse = ""))
}

# Each table's SQL, from the last run.
export_queries <- function(p) {
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(inputs)) fz_abort("MATCHING_NOT_RUN", "Run matching first.")
  mapping <- from_json(inputs)$cleaning
  fuzzy <- from_json(inputs)$fuzzy
  datasets <- mapping$datasets
  panel <- is_panel(datasets)
  sides <- export_sides(p, datasets)
  dedupe <- identical(datasets$mode, "dedupe")
  # A Panel whose run linked Households names each Record's.
  households <- panel && query_value(p$con, "SELECT count(*) > 0 FROM household_ids")
  member <- sprintf("g.side = %s AND g.record_id = p.a", if (panel) wave_position_sql(datasets, "p.dataset_a") else "0")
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
  verdicts <- run_verdict_join(datasets)
  waiting <- sprintf("SELECT p.dataset_a, p.dataset_b, p.a, p.b FROM match_pairs p %s
             WHERE (p.band = 'review' AND v.verdict IS NULL) OR (v.verdict = 'uncertain')", verdicts)
  rows <- vapply(sides, function(side) {
    ids <- vapply(id_columns, function(column) {
      value <- if (column %in% side$source_id) sprintf("CAST(r.%s AS VARCHAR)", sql_identifier(column)) else "NULL::VARCHAR"
      sprintf(", %s AS %s", value, sql_identifier(header(column)))
    }, "")
    values <- vapply(fields, function(f) {
      sprintf(", %s AS %s", joined_sql(columns_in(mapping, f, side$id)), sql_identifier(f$name))
    }, "")
    # Deduplicating, a Record can be either end of a pair.
    reviewed <- if (dedupe) sprintf("SELECT a FROM (%s) UNION SELECT b FROM (%s)", waiting, waiting)
      # A Panel's pairs name the Waves of their ends.
      else if (panel) sprintf("SELECT a FROM (%s) WHERE dataset_a = %s UNION SELECT b FROM (%s) WHERE dataset_b = %s",
        waiting, side$id, waiting, side$id)
      else if (side$index == 0) sprintf("SELECT a FROM (%s)", waiting)
      else sprintf("SELECT b FROM (%s)", waiting)
    # A Panel's Records are named by Panel ID and Wave.
    who <- if (panel) sprintf("i.panel_id,%s %d AS side, %d AS wave, %s AS dataset, DATE '%s' AS reference_date",
        if (households) " h.household_id," else "", side$index, side$index + 1L, sql_string(side$name),
        datasets$waves[[side$index + 1]]$referenceDate)
      else sprintf("g.group_id, %d AS side, %s AS dataset", side$index, sql_string(side$name))
    status <- if (panel) c("followed", "single") else c("matched", "unmatched")
    panel_ids <- if (panel) sprintf("LEFT JOIN panel_ids i ON i.dataset = %s AND i.record_id = r.record_id
             LEFT JOIN household_ids h ON h.dataset = %s AND h.record_id = r.record_id", side$id, side$id) else ""
    sprintf("SELECT %s, r.record_id,
                    CASE WHEN s.size > 1 THEN '%s'
                         WHEN r.record_id IN (%s) THEN 'review'
                         ELSE '%s' END AS match_status,
                    l.lowest_score
                    %s%s
             FROM %s r
             JOIN group_members g ON g.side = %d AND g.record_id = r.record_id
             JOIN group_sizes s ON s.group_id = g.group_id
             LEFT JOIN lowest l ON l.group_id = g.group_id
             %s",
      who, status[1], reviewed, status[2], paste(ids, collapse = ""), paste(values, collapse = ""),
      raw_table(side$id), side$index, panel_ids)
  }, "")
  long <- sprintf("WITH group_sizes AS (SELECT group_id, count(*) AS size FROM group_members GROUP BY group_id),
          lowest AS (
              SELECT g.group_id, round(min(p.score), 1) AS lowest_score
              FROM match_pairs p JOIN group_members g ON %s
              WHERE p.linked GROUP BY g.group_id
          )
     SELECT * EXCLUDE (side) FROM (%s) ORDER BY %s", member, paste(rows, collapse = " UNION ALL "),
    if (panel) paste0(BY_PANEL_ID, ", side, record_id") else "group_id, side, record_id")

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
  decisions <- if (!panel) sprintf("SELECT action, decided_at, a AS a_record_id, b AS b_record_id, previous, verdict, undoes
             FROM decisions WHERE %s ORDER BY seq", run_decided_on(datasets))
  if (panel) {
    wide <- panel_wide(datasets, sides, households, record_columns)
    pairs <- panel_pairs(datasets, sides, verdicts, levels, member)
    decisions <- sprintf("SELECT action, decided_at, %s AS a_dataset, a AS a_record_id,
                %s AS b_dataset, b AS b_record_id, previous, verdict, undoes
         FROM decisions WHERE %s ORDER BY seq",
      dataset_name_sql(sides, "dataset_a"), dataset_name_sql(sides, "dataset_b"), run_decided_on(datasets))
  }
  # Changes and events name any Dataset, as a Wave may since have left the Panel.
  all <- fz_datasets(p)
  every <- lapply(seq_len(nrow(all)), function(i) list(id = all$id[i], name = all$name[i]))
  wave <- if (panel) wave_position_sql(datasets, "dataset") else "NULL"
  id_changes <- sprintf("SELECT changed_at, %s AS dataset, %s + 1 AS wave, record_id,
            old AS old_panel_id, new AS new_panel_id,
            CASE reason WHEN 'broughtInClash' THEN 'brought_in_clash' ELSE reason END AS reason,
            seq >= coalesce((SELECT max(changes_from) FROM panel_id_next), 0) AS in_last_run
     FROM panel_id_changes ORDER BY seq", dataset_name_sql(every, "dataset"), wave)
  dates <- if (panel) paste(vapply(datasets$waves, function(w) sprintf(" WHEN %s THEN DATE '%s'", w$dataset, w$referenceDate), ""), collapse = "") else ""
  household_events <- sprintf("SELECT household_id, %s AS dataset, %s + 1 AS wave,
            (CASE dataset%s END) AS reference_date, kind AS event, other AS other_household_id
     FROM household_events ORDER BY seq", dataset_name_sql(every, "dataset"), wave, dates)
  list(summary = summary_query(p), long = long, wide = wide, pairs = pairs, decisions = decisions,
    id_changes = id_changes, household_events = household_events)
}

# A row per Panel member: its Panel ID (its first Record's), the Waves it is
# in as `1` and `0`, then each Wave's Record ID, Household ID when
# `households`, and columns, prefixed `w1_`, `w2_` and on (as the engine's
# panel_wide).
panel_wide <- function(datasets, sides, households, record_columns) {
  columns <- ""
  joins <- ""
  presence <- character()
  for (side in sides) {
    i <- side$index
    prefix <- sprintf("w%d_", i + 1L)
    alias <- sprintf("r%d", i)
    household <- if (households) sprintf(", h%d.household_id AS %s", i, sql_identifier(paste0(prefix, "household_id"))) else ""
    columns <- paste0(columns, sprintf(", %s.record_id AS %s%s%s", alias, sql_identifier(paste0(prefix, "record_id")),
      household, record_columns(side, alias, prefix)))
    joins <- paste0(joins, sprintf(" LEFT JOIN group_members g%d ON g%d.group_id = m.group_id AND g%d.side = %d
          LEFT JOIN %s %s ON %s.record_id = g%d.record_id", i, i, i, i, raw_table(side$id), alias, alias, i))
    if (households) {
      joins <- paste0(joins, sprintf(" LEFT JOIN household_ids h%d ON h%d.dataset = %s AND h%d.record_id = g%d.record_id",
        i, i, side$id, i, i))
    }
    presence <- c(presence, sprintf("if(%s.record_id IS NULL, '0', '1')", alias))
  }
  wave_dataset <- sprintf("(CASE g.side%s END)",
    paste(sprintf(" WHEN %d THEN %s", seq_along(sides) - 1L, dataset_ids(datasets)), collapse = ""))
  sprintf("SELECT m.panel_id, concat(%s) AS presence%s
     FROM (SELECT g.group_id, arg_min(i.panel_id, g.side) AS panel_id
           FROM group_members g
           LEFT JOIN panel_ids i ON i.dataset = %s AND i.record_id = g.record_id
           GROUP BY g.group_id) m
     %s
     ORDER BY %s", paste(presence, collapse = ", "), columns, wave_dataset, joins, BY_PANEL_ID)
}

# Every kept Panel pair with the Panel ID of its earlier end, the Dataset and
# Wave of each end, and whether it was found across a gap or lost one-to-one.
panel_pairs <- function(datasets, sides, verdicts, levels, member) {
  wave_a <- wave_position_sql(datasets, "p.dataset_a")
  wave_b <- wave_position_sql(datasets, "p.dataset_b")
  sprintf("SELECT * EXCLUDE (group_id) FROM (
         SELECT g.group_id, i.panel_id,
                %s AS a_dataset, %s + 1 AS a_wave, p.a AS a_record_id,
                %s AS b_dataset, %s + 1 AS b_wave, p.b AS b_record_id,
                nullif(array_to_string(p.rules, '; '), '') AS rules,
                round(p.score, 1) AS score,
                CASE p.band WHEN 'nonMatch' THEN 'non_match' ELSE p.band END AS band,
                %s - %s > 1 AS across_gap,
                coalesce(p.lost_one_to_one, FALSE) AS lost_one_to_one,
                v.verdict, CASE WHEN v.verdict IS NOT NULL THEN v.decided_at END AS decided_at%s
         FROM match_pairs p
         %s
         JOIN group_members g ON %s
         LEFT JOIN panel_ids i ON i.dataset = p.dataset_a AND i.record_id = p.a
     ) ORDER BY %s, a_wave, a_record_id, b_record_id",
    dataset_name_sql(sides, "p.dataset_a"), wave_a, dataset_name_sql(sides, "p.dataset_b"), wave_b,
    wave_b, wave_a, levels, verdicts, member, BY_PANEL_ID)
}

# One row of the last run's and review's figures, as SQL.
summary_query <- function(p) {
  run <- fz_matching_summary(p)
  review <- fz_review_status(p)
  datasets <- run_datasets(p)
  # A Panel counts its members, and how many were seen in one Wave.
  groups <- if (is_panel(datasets)) {
    members <- DBI::dbGetQuery(p$con, "SELECT count(*) AS n, count(*) FILTER (WHERE size > 1) AS followed
      FROM (SELECT count(*) AS size FROM group_members GROUP BY group_id)")
    c(waves = length(datasets$waves), panel_members = members$n, followed_members = members$followed,
      single_wave_members = members$n - members$followed)
  } else {
    c(groups = run$groups, largest_group = run$largestGroup)
  }
  figures <- c(
    records = sum(vapply(run$records, function(s) as.numeric(s$records), 0)),
    matched_records = run$matchedRecords, unmatched_records = run$unmatchedRecords,
    groups,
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
  ids <- dataset_ids(inputs$cleaning$datasets)
  counts <- DBI::dbGetQuery(p$con, "SELECT (SELECT count(*) FROM group_members) AS records,
      (SELECT count(*) FROM match_pairs) AS pairs, (SELECT count(DISTINCT group_id) FROM group_members) AS groups")
  manifest <- list(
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
  # A Panel's Waves, naming the prefix of each one's columns in Wide.
  if (is_panel(inputs$cleaning$datasets)) {
    manifest$waves <- lapply(seq_along(ids), function(i) list(prefix = sprintf("w%d_", i),
      dataset = datasets$name[datasets$id == ids[i]], referenceDate = inputs$cleaning$datasets$waves[[i]]$referenceDate))
  }
  manifest
}
