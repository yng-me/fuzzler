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
  rebuild_groups(p, NULL, FALSE)
}

#' Pair details
#'
#' One of the last run's pairs: both Records as imported, and how each
#' compared Field scored under the run's settings.
#'
#' @inheritParams fz_records
#' @param a,b The pair's Record IDs, as [fz_matched_pairs()] gives them.
#' @return A list: `a` and `b` (each Record's imported values, a one-row data
#'   frame), `fields` (a data frame of each compared Field's cleaned values,
#'   `level`, `similarity`, `weight`, `points` (its share of a weighted
#'   Score) and `match_weight` (log2(m / u) under probabilistic scoring)),
#'   and the pair's `score`, `match_weight`, `band`, `rules`, `blocks`,
#'   `vetoed`, `verdict`, `decided_at` and `lost_one_to_one`.
#' @export
fz_pair_details <- function(p, a, b) {
  check_project(p)
  pairing <- run_pairing(p)
  inputs <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))
  mapping <- inputs$cleaning
  # A run made before pairs named their Datasets has only its own two.
  pair <- DBI::dbGetQuery(p$con, sprintf("SELECT p.score, p.band, p.rules, p.blocks, p.vetoed,
        v.verdict, v.decided_at, coalesce(p.lost_one_to_one, FALSE) AS lost_one_to_one
      FROM (SELECT * FROM match_pairs WHERE coalesce(dataset_a, %s) = %s AND coalesce(dataset_b, %s) = %s
            AND a = ? AND b = ?) p %s", pairing[1], pairing[1], pairing[2], pairing[2], verdict_join(pairing)),
    params = list(a, b))
  if (nrow(pair) == 0) fz_abort("PAIR_NOT_FOUND", "That pair is not in the last run's results.")
  record <- function(id, record_id) {
    DBI::dbGetQuery(p$con, sprintf("SELECT record_id, * EXCLUDE (record_id) FROM %s WHERE record_id = ?", raw_table(id)), params = list(record_id))
  }
  fields <- data.frame(field = character(), a = character(), b = character(), level = character(),
    similarity = numeric(), weight = numeric(), points = numeric(), match_weight = numeric())
  match_weight <- NA_real_
  if (!is.null(inputs$fuzzy)) {
    scored <- scored_fields(inputs$fuzzy, mapping)
    scorer <- if (identical(inputs$fuzzy$scoring, "probabilistic")) probabilistic_scorer(p, mapping, scored)
    columns <- unlist(lapply(seq_along(scored), function(i) {
      compared <- comparison_sql(scored[[i]], "x", "y")
      column <- sql_identifier(scored[[i]]$scoring$field)
      c(sprintf("CAST(x.%s AS VARCHAR)", column), sprintf("CAST(y.%s AS VARCHAR)", column), compared$level, compared$similarity,
        if (is.null(scorer)) "NULL::DOUBLE" else field_weight_sql(scorer, i, scored, "x", "y"))
    }))
    row <- DBI::dbGetQuery(p$con, sprintf("SELECT %s, %s FROM %s x, %s y WHERE x.record_id = ? AND y.record_id = ?",
      paste(columns, collapse = ", "), if (is.null(scorer)) "NULL::DOUBLE" else match_weight_sql(scorer, scored, "x", "y"),
      sounds_sql(scored, clean_table(pairing[1])), sounds_sql(scored, clean_table(pairing[2]))), params = list(a, b))
    n <- length(scored)
    at <- function(k) unlist(row[5 * (seq_len(n) - 1) + k])
    weights <- vapply(scored, function(s) s$scoring$weight, 0)
    level <- at(3)
    possible <- sum(weights[level != "missing"])
    fields <- data.frame(field = vapply(scored, function(s) s$scoring$field, ""), a = at(1), b = at(2),
      level = level, similarity = as.numeric(at(4)), weight = weights,
      points = if (is.null(scorer) && possible > 0) 100 * weights * c(exact = 1, close = CLOSE_CREDIT, partial = PARTIAL_CREDIT,
        disagree = 0, missing = 0)[level] / possible else 0,
      match_weight = as.numeric(at(5)), row.names = NULL)
    match_weight <- row[[ncol(row)]]
  }
  list(a = record(pairing[1], a), b = record(pairing[2], b), fields = fields,
    score = pair$score, match_weight = match_weight, band = pair$band,
    rules = as.character(pair$rules[[1]]), blocks = as.character(pair$blocks[[1]]),
    vetoed = pair$vetoed, verdict = pair$verdict, decided_at = if (is.na(pair$verdict)) NA_character_ else pair$decided_at,
    lost_one_to_one = pair$lost_one_to_one)
}
