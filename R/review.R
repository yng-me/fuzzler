# Reviewing pairs (as the engine's review.rs, and rebuild_groups in
# thresholds.rs): Verdicts, the Decisions that set them, undo, and Match
# groups rebuilt from the Verdicts without re-scoring.

VERDICTS <- c("matched", "unmatched", "uncertain")

# The Datasets the last run's pairs join, as Verdicts name them.
run_pairing <- function(p) {
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(inputs)) fz_abort("MATCHING_NOT_RUN", "Run matching first.")
  ids <- mapping_ids(from_json(inputs)$cleaning$datasets)
  if (length(ids) > 1) ids else c(ids, ids)
}

decided_on <- function(pairing) sprintf("dataset_a = %s AND dataset_b = %s", pairing[1], pairing[2])

# Rows of `decisions` on `pairing` whose action can still be undone.
undoable_sql <- function(pairing) {
  mine <- decided_on(pairing)
  sprintf("%s AND undoes IS NULL
     AND action NOT IN (SELECT undoes FROM decisions WHERE %s AND undoes IS NOT NULL)", mine, mine)
}

#' Review pairs
#'
#' After [fz_run_matching()], pairs whose Score falls between the thresholds
#' are in Band Review. `fz_review_pairs()` lists those still without a
#' Verdict. `fz_set_verdicts()` judges pairs Matched, Unmatched or Uncertain
#' (or clears their Verdict) as one action, recorded in the Decisions that
#' `fz_decisions()` lists and `fz_undo()` reverts. Verdicts are kept across
#' runs. `fz_update_groups()` rebuilds the Match groups from the current
#' Verdicts without matching again; `fz_review_status()` counts what is left
#' to review and how many Verdicts the groups do not follow yet.
#'
#' @inheritParams fz_records
#' @param a,b Record IDs of the pairs, as [fz_matched_pairs()] gives them.
#' @param verdict `"matched"`, `"unmatched"`, `"uncertain"`, or `NULL` to clear.
#' @param action The action to undo, from `fz_decisions()`; by default the
#'   latest that is not an undo and was not undone.
#' @return `fz_set_verdicts()` and `fz_undo()`: how many pairs changed.
#'   `fz_review_pairs()`: a data frame of `a`, `b`, `score` and `rules`.
#'   `fz_decisions()`: a data frame, newest first. `fz_review_status()`: a
#'   list of counts. `fz_update_groups()`: `p`, invisibly.
#' @export
fz_set_verdicts <- function(p, a, b, verdict) {
  check_project(p)
  if (!is.null(verdict) && !(length(verdict) == 1 && verdict %in% VERDICTS)) {
    fz_abort("INVALID_VERDICT", "`verdict` must be \"matched\", \"unmatched\", \"uncertain\" or NULL.")
  }
  if (length(a) != length(b)) fz_abort("INVALID_PAIRS", "`a` and `b` must be the same length.")
  pairing <- run_pairing(p)
  if (length(a) == 0) return(0)
  DBI::dbWriteTable(p$con, "chosen_input", data.frame(a = as.character(a), b = as.character(b)),
    temporary = TRUE, overwrite = TRUE)
  on.exit(drop_temp_tables(p, c("chosen_input", "chosen_pairs")), add = TRUE)
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE chosen_pairs AS
      SELECT DISTINCT %s::BIGINT AS dataset_a, %s::BIGINT AS dataset_b, a::BIGINT AS a, b::BIGINT AS b,
             %s AS verdict
      FROM chosen_input", pairing[1], pairing[2], if (is.null(verdict)) "NULL::VARCHAR" else sql_string(verdict)))
  kept <- query_value(p$con, sprintf("SELECT count(*) FROM chosen_pairs c JOIN match_pairs p
      ON coalesce(p.dataset_a, %s) = c.dataset_a AND coalesce(p.dataset_b, %s) = c.dataset_b
         AND p.a = c.a AND p.b = c.b", pairing[1], pairing[2]))
  if (kept < query_value(p$con, "SELECT count(*) FROM chosen_pairs")) {
    fz_abort("PAIR_NOT_FOUND", "That pair is not in the last run's results.")
  }
  decide_chosen(p, NULL)
}

#' @rdname fz_set_verdicts
#' @export
fz_undo <- function(p, action = NULL) {
  check_project(p)
  pairing <- run_pairing(p)
  if (is.null(action)) {
    action <- query_value(p$con, sprintf("SELECT max(action) FROM decisions WHERE %s", undoable_sql(pairing)))
    if (is.na(action)) fz_abort("NOTHING_TO_UNDO", "There is nothing to undo.")
  }
  action <- as.integer(action)
  if (!query_value(p$con, sprintf("SELECT count(*) > 0 FROM decisions WHERE action = %d AND %s", action, undoable_sql(pairing)))) {
    fz_abort("CANNOT_UNDO", "That action cannot be undone: it is an undo, was already undone, or is not in this project.")
  }
  on.exit(drop_temp_tables(p, "chosen_pairs"), add = TRUE)
  # Pairs whose Verdict changed since are left alone.
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE chosen_pairs AS
      SELECT d.dataset_a, d.dataset_b, d.a, d.b, d.previous AS verdict
      FROM (SELECT * FROM decisions WHERE %s) d
      LEFT JOIN verdicts v ON v.dataset_a = d.dataset_a AND v.dataset_b = d.dataset_b
                           AND v.a = d.a AND v.b = d.b
      WHERE d.action = %d AND coalesce(v.verdict, '') = coalesce(d.verdict, '')", decided_on(pairing), action))
  decide_chosen(p, action)
}

# Records one action giving every pair in temp table `chosen_pairs` its
# verdict, skipping pairs that already have it; an undo of `undoes` if set.
decide_chosen <- function(p, undoes) {
  now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  in_transaction(p, {
    DBI::dbExecute(p$con, "CREATE OR REPLACE TEMP TABLE changes AS
        SELECT c.dataset_a, c.dataset_b, c.a, c.b, v.verdict AS previous, c.verdict, v.grouped
        FROM chosen_pairs c
        LEFT JOIN verdicts v ON v.dataset_a = c.dataset_a AND v.dataset_b = c.dataset_b
                             AND v.a = c.a AND v.b = c.b
        WHERE coalesce(v.verdict, '') <> coalesce(c.verdict, '')")
    changed <- query_value(p$con, "SELECT count(*) FROM changes")
    if (changed > 0) {
      DBI::dbExecute(p$con, sprintf("INSERT INTO decisions
          SELECT (SELECT coalesce(max(seq), 0) FROM decisions)
                     + row_number() OVER (ORDER BY dataset_a, dataset_b, a, b),
                 (SELECT coalesce(max(action), 0) + 1 FROM decisions),
                 dataset_a, dataset_b, a, b, previous, verdict, %s, %s
          FROM changes", sql_string(now), if (is.null(undoes)) "NULL" else undoes))
      DBI::dbExecute(p$con, "DELETE FROM verdicts
          WHERE (dataset_a, dataset_b, a, b) IN (SELECT dataset_a, dataset_b, a, b FROM changes)")
      DBI::dbExecute(p$con, sprintf("INSERT INTO verdicts
          SELECT dataset_a, dataset_b, a, b, verdict, %s, grouped FROM changes", sql_string(now)))
    }
    DBI::dbExecute(p$con, "DROP TABLE changes")
  })
  changed
}

#' @rdname fz_set_verdicts
#' @export
fz_review_pairs <- function(p, n = Inf) {
  check_project(p)
  pairing <- run_pairing(p)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  pairs <- DBI::dbGetQuery(p$con, paste0(sprintf("SELECT p.a, p.b, p.score, p.rules FROM review_pairs p %s
      WHERE v.verdict IS NULL ORDER BY p.score DESC NULLS LAST, p.a, p.b", verdict_join(pairing)), limit))
  pairs$rules <- I(lapply(pairs$rules, as.character))
  pairs
}

#' @rdname fz_set_verdicts
#' @export
fz_decisions <- function(p, n = Inf) {
  check_project(p)
  pairing <- run_pairing(p)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  DBI::dbGetQuery(p$con, paste0(sprintf("SELECT action, a, b, previous, verdict, decided_at, undoes
      FROM decisions WHERE %s ORDER BY seq DESC", decided_on(pairing)), limit))
}

#' @rdname fz_set_verdicts
#' @export
fz_review_status <- function(p) {
  check_project(p)
  if (is.na(query_value(p$con, "SELECT inputs FROM matching_run"))) {
    return(list(to_review = 0, uncertain = 0, matched = 0, unmatched = 0, pending = 0))
  }
  pairing <- run_pairing(p)
  counts <- DBI::dbGetQuery(p$con, sprintf("SELECT
        count(*) FILTER (WHERE p.band = 'review' AND v.verdict IS NULL) AS to_review,
        count(*) FILTER (WHERE v.verdict = 'uncertain') AS uncertain,
        count(*) FILTER (WHERE v.verdict = 'matched') AS matched,
        count(*) FILTER (WHERE v.verdict = 'unmatched') AS unmatched
      FROM match_pairs p %s", verdict_join(pairing)))
  c(as.list(counts), pending = query_value(p$con, sprintf("SELECT count(*) FROM verdicts
      WHERE %s AND coalesce(verdict, '') <> coalesce(grouped, '')", decided_on(pairing))))
}

#' @rdname fz_set_verdicts
#' @export
fz_update_groups <- function(p) {
  check_project(p)
  pairing <- run_pairing(p)
  datasets <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))$cleaning$datasets
  summary <- fz_matching_summary(p)
  on.exit(drop_temp_tables(p, RUN_TEMP_TABLES), add = TRUE)
  # Only pairs that can be linked are staged, and only changed links are stored.
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS
      SELECT p.a, p.b, p.dataset_a, p.dataset_b, p.band, v.verdict
      FROM match_pairs p %s
      WHERE p.band = 'match' OR v.verdict = 'matched'", verdict_join(pairing)))
  stage_groups(p, datasets)
  figures <- group_figures(p, datasets)
  summary[names(figures)] <- figures
  linked <- sprintf("SELECT 1 FROM (SELECT * FROM pair_stage WHERE %s) s
      WHERE s.a = match_pairs.a AND s.b = match_pairs.b
        AND s.dataset_a IS NOT DISTINCT FROM match_pairs.dataset_a
        AND s.dataset_b IS NOT DISTINCT FROM match_pairs.dataset_b", LINKED_SQL)
  in_transaction(p, {
    for (sql in c(sprintf("UPDATE match_pairs SET linked = FALSE WHERE linked AND NOT EXISTS (%s)", linked),
      sprintf("UPDATE match_pairs SET linked = TRUE WHERE NOT linked AND EXISTS (%s)", linked),
      REVIEW_PAIRS_SQL,
      "DELETE FROM group_members",
      "INSERT INTO group_members SELECT side, record_id, group_id FROM group_stage",
      group_summary_sql(),
      sprintf("UPDATE verdicts SET grouped = verdict WHERE %s", decided_on(pairing)),
      sprintf("DELETE FROM verdicts WHERE %s AND verdict IS NULL", decided_on(pairing)))) {
      DBI::dbExecute(p$con, sql)
    }
    DBI::dbExecute(p$con, "UPDATE matching_run SET summary = ?", params = list(to_json(summary)))
  })
  invisible(p)
}
