# Reviewing pairs (as the engine's review.rs, and rebuild_groups in
# thresholds.rs): Verdicts, the Decisions that set them, undo, and Match
# groups rebuilt from the Verdicts without re-scoring.

VERDICTS <- c("matched", "unmatched", "uncertain")

# The Datasets the last run took part with.
run_datasets <- function(p) {
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(inputs)) fz_abort("MATCHING_NOT_RUN", "Run matching first.")
  from_json(inputs)$cleaning$datasets
}

# The Datasets a Dedupe or Link run's pairs join, as Verdicts name them.
pairing_of <- function(datasets) {
  ids <- mapping_ids(datasets)
  if (length(ids) > 1) ids else c(ids, ids)
}

run_pairing <- function(p) pairing_of(run_datasets(p))

decided_on <- function(pairing) sprintf("dataset_a = %s AND dataset_b = %s", pairing[1], pairing[2])

is_panel <- function(datasets) identical(datasets$mode, "panel")

# SQL joining each pair in alias `p` to its Verdict, as alias `v`: a
# Panel's pairs name their own Waves.
run_verdict_join <- function(datasets) {
  if (!is_panel(datasets)) return(verdict_join(pairing_of(datasets)))
  "LEFT JOIN verdicts v ON v.dataset_a = p.dataset_a AND v.dataset_b = p.dataset_b AND v.a = p.a AND v.b = p.b"
}

# The Datasets of `n` pairs: a Panel's as given, by name or ID, else the run's own.
pair_datasets <- function(p, datasets, dataset_a, dataset_b, n) {
  if (!is_panel(datasets)) {
    pairing <- pairing_of(datasets)
    return(list(a = rep(pairing[1], n), b = rep(pairing[2], n)))
  }
  if (is.null(dataset_a) || is.null(dataset_b)) {
    fz_abort("INVALID_PAIRS", "A Panel's pairs need `dataset_a` and `dataset_b`: the Waves of `a` and `b`.")
  }
  id <- function(d) rep_len(vapply(as.list(d), function(x) as.numeric(dataset_id(p, x)), 0), n)
  list(a = id(dataset_a), b = id(dataset_b))
}

# Rows of `decisions` on `datasets` whose action can still be undone.
undoable_sql <- function(datasets) {
  mine <- run_decided_on(datasets)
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
#' @param dataset_a,dataset_b In a Panel, the Waves of `a` and `b`: their
#'   Datasets by name or ID, recycled; ignored otherwise.
#' @param verdict `"matched"`, `"unmatched"`, `"uncertain"`, or `NULL` to clear.
#' @param action The action to undo, from `fz_decisions()`; by default the
#'   latest that is not an undo and was not undone.
#' @return `fz_set_verdicts()` and `fz_undo()`: how many pairs changed.
#'   `fz_review_pairs()`: a data frame of `a`, `b`, `score` and `rules`;
#'   in a Panel, `dataset_a` and `dataset_b` first.
#'   `fz_decisions()`: a data frame, newest first; in a Panel, with each
#'   pair's `dataset_a` and `dataset_b`. `fz_review_status()`: a
#'   list of counts. `fz_update_groups()`: `p`, invisibly.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' pair <- fz_matched_pairs(p, n = 1)
#' fz_set_verdicts(p, a = pair$a[1], b = pair$b[1], verdict = "matched")
#' fz_review_status(p)
#' fz_decisions(p)
#' fz_undo(p)
#' fz_review_pairs(p, n = 3)
#' fz_update_groups(p)
#' fz_close_project(p)
fz_set_verdicts <- function(p, a, b, verdict, dataset_a = NULL, dataset_b = NULL) {
  check_project(p)
  if (!is.null(verdict) && !(length(verdict) == 1 && verdict %in% VERDICTS)) {
    fz_abort("INVALID_VERDICT", "`verdict` must be \"matched\", \"unmatched\", \"uncertain\" or NULL.")
  }
  if (length(a) != length(b)) fz_abort("INVALID_PAIRS", "`a` and `b` must be the same length.")
  datasets <- run_datasets(p)
  if (length(a) == 0) return(0)
  in_datasets <- pair_datasets(p, datasets, dataset_a, dataset_b, length(a))
  # A run made before pairs named their Datasets has only its own two.
  pairing <- if (is_panel(datasets)) c(0, 0) else pairing_of(datasets)
  DBI::dbWriteTable(p$con, "chosen_input", data.frame(dataset_a = as.character(in_datasets$a),
      dataset_b = as.character(in_datasets$b), a = as.character(a), b = as.character(b)),
    temporary = TRUE, overwrite = TRUE)
  on.exit(drop_temp_tables(p, c("chosen_input", "chosen_pairs")), add = TRUE)
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE chosen_pairs AS
      SELECT DISTINCT dataset_a::BIGINT AS dataset_a, dataset_b::BIGINT AS dataset_b, a::BIGINT AS a, b::BIGINT AS b,
             %s AS verdict
      FROM chosen_input", if (is.null(verdict)) "NULL::VARCHAR" else sql_string(verdict)))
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
  datasets <- run_datasets(p)
  if (is.null(action)) {
    action <- query_value(p$con, sprintf("SELECT max(action) FROM decisions WHERE %s", undoable_sql(datasets)))
    if (is.na(action)) fz_abort("NOTHING_TO_UNDO", "There is nothing to undo.")
  }
  action <- as.integer(action)
  if (!query_value(p$con, sprintf("SELECT count(*) > 0 FROM decisions WHERE action = %d AND %s", action, undoable_sql(datasets)))) {
    fz_abort("CANNOT_UNDO", "That action cannot be undone: it is an undo, was already undone, or is not in this project.")
  }
  on.exit(drop_temp_tables(p, "chosen_pairs"), add = TRUE)
  # Pairs whose Verdict changed since are left alone.
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE chosen_pairs AS
      SELECT d.dataset_a, d.dataset_b, d.a, d.b, d.previous AS verdict
      FROM (SELECT * FROM decisions WHERE %s) d
      LEFT JOIN verdicts v ON v.dataset_a = d.dataset_a AND v.dataset_b = d.dataset_b
                           AND v.a = d.a AND v.b = d.b
      WHERE d.action = %d AND coalesce(v.verdict, '') = coalesce(d.verdict, '')", run_decided_on(datasets), action))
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
  datasets <- run_datasets(p)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  pairs <- DBI::dbGetQuery(p$con, paste0(sprintf("SELECT %sp.a, p.b, p.score, p.rules FROM review_pairs p %s
      WHERE v.verdict IS NULL ORDER BY p.score DESC NULLS LAST, p.dataset_a, p.dataset_b, p.a, p.b",
    if (is_panel(datasets)) "p.dataset_a, p.dataset_b, " else "", run_verdict_join(datasets)), limit))
  pairs$rules <- I(lapply(pairs$rules, as.character))
  pairs
}

#' @rdname fz_set_verdicts
#' @export
fz_decisions <- function(p, n = Inf) {
  check_project(p)
  datasets <- run_datasets(p)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  DBI::dbGetQuery(p$con, paste0(sprintf("SELECT action, %sa, b, previous, verdict, decided_at, undoes
      FROM decisions WHERE %s ORDER BY seq DESC", if (is_panel(datasets)) "dataset_a, dataset_b, " else "",
    run_decided_on(datasets)), limit))
}

#' @rdname fz_set_verdicts
#' @export
fz_review_status <- function(p) {
  check_project(p)
  if (is.na(query_value(p$con, "SELECT inputs FROM matching_run"))) {
    return(list(to_review = 0, uncertain = 0, matched = 0, unmatched = 0, pending = 0))
  }
  datasets <- run_datasets(p)
  counts <- DBI::dbGetQuery(p$con, sprintf("SELECT
        count(*) FILTER (WHERE p.band = 'review' AND v.verdict IS NULL) AS to_review,
        count(*) FILTER (WHERE v.verdict = 'uncertain') AS uncertain,
        count(*) FILTER (WHERE v.verdict = 'matched') AS matched,
        count(*) FILTER (WHERE v.verdict = 'unmatched') AS unmatched
      FROM match_pairs p %s", run_verdict_join(datasets)))
  c(as.list(counts), pending = query_value(p$con, sprintf("SELECT count(*) FROM verdicts
      WHERE %s AND coalesce(verdict, '') <> coalesce(grouped, '')", run_decided_on(datasets))))
}

#' @rdname fz_set_verdicts
#' @export
fz_update_groups <- function(p) {
  check_project(p)
  run_datasets(p)
  # Re-banded at the run's own thresholds, so one-to-one linking runs again.
  fuzzy <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))$fuzzy
  rebuild_groups(p, if (!is.null(fuzzy)) c(fuzzy$upperThreshold, fuzzy$lowerThreshold), FALSE)
}

#' Pair details
#'
#' One of the last run's pairs: both Records as imported, and how each
#' compared Field scored under the run's settings.
#'
#' @inheritParams fz_records
#' @param a,b The pair's Record IDs, as [fz_matched_pairs()] gives them.
#' @param dataset_a,dataset_b In a Panel, the Waves of `a` and `b`, by name
#'   or ID; ignored otherwise.
#' @return A list: `a` and `b` (each Record's imported values, a one-row data
#'   frame), `fields` (a data frame of each compared Field's cleaned values,
#'   `level`, `similarity`, `weight`, `points` (its share of a weighted
#'   Score) and `match_weight` (log2(m / u) under probabilistic scoring)),
#'   and the pair's `score`, `match_weight`, `band`, `rules`, `blocks`,
#'   `vetoed`, `verdict`, `decided_at` and `lost_one_to_one`; in a Panel,
#'   `across_gap` too: whether the pair skips a Wave.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' pair <- fz_matched_pairs(p, n = 1)
#' details <- fz_pair_details(p, pair$a[1], pair$b[1])
#' details$fields[, c("field", "a", "b", "level")]
#' fz_close_project(p)
fz_pair_details <- function(p, a, b, dataset_a = NULL, dataset_b = NULL) {
  check_project(p)
  datasets <- run_datasets(p)
  in_datasets <- pair_datasets(p, datasets, dataset_a, dataset_b, 1)
  pairing <- c(in_datasets$a, in_datasets$b)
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
  fields <- no_fields()
  match_weight <- NA_real_
  if (!is.null(inputs$fuzzy)) {
    # In a Panel, ages are compared allowing for the years between the two Waves.
    years <- if (is_panel(datasets)) {
      wave <- function(id) Filter(function(w) w$dataset == id, datasets$waves)[[1]]
      years_between(wave(pairing[1]), wave(pairing[2]))
    } else 0
    compared <- compare_pair(p, inputs$fuzzy, mapping, clean_table(pairing[1]), a, clean_table(pairing[2]), b, years)
    fields <- compared$fields
    match_weight <- compared$match_weight
  }
  details <- list(a = record(pairing[1], a), b = record(pairing[2], b), fields = fields,
    score = pair$score, match_weight = match_weight, band = pair$band,
    rules = as.character(pair$rules[[1]]), blocks = as.character(pair$blocks[[1]]),
    vetoed = pair$vetoed, verdict = pair$verdict, decided_at = if (is.na(pair$verdict)) NA_character_ else pair$decided_at,
    lost_one_to_one = pair$lost_one_to_one)
  if (is_panel(datasets)) {
    at <- match(pairing, dataset_ids(datasets))
    details$across_gap <- at[2] > at[1] + 1
  }
  details
}

no_fields <- function() {
  data.frame(field = character(), a = character(), b = character(), level = character(),
    similarity = numeric(), weight = numeric(), points = numeric(), match_weight = numeric())
}

# Record `a` of cleaned table `table_a` against record `b` of `table_b` under
# fuzzy `settings`, the second `years` after the first (as the engine's
# compare_in and field_scores): each compared Field's cleaned values, level,
# similarity, weight, points and Match weight, and the Score and Match
# weight of the pair.
compare_pair <- function(p, settings, mapping, table_a, a, table_b, b, years = 0) {
  scored <- lapply(scored_fields(settings, mapping), function(s) {
    s$years_between <- years
    s
  })
  if (length(scored) == 0) return(list(fields = no_fields(), score = NA_real_, match_weight = NA_real_))
  scorer <- if (identical(settings$scoring, "probabilistic")) probabilistic_scorer(p, mapping, scored)
  columns <- unlist(lapply(seq_along(scored), function(i) {
    compared <- comparison_sql(scored[[i]], "x", "y")
    column <- sql_identifier(scored[[i]]$scoring$field)
    c(sprintf("CAST(x.%s AS VARCHAR)", column), sprintf("CAST(y.%s AS VARCHAR)", column), compared$level, compared$similarity,
      if (is.null(scorer)) "NULL::DOUBLE" else field_weight_sql(scorer, i, scored, "x", "y"))
  }))
  score <- if (is.null(scorer)) score_sql(scored, "x", "y") else probabilistic_score_sql(scored, scorer, "x", "y")
  row <- DBI::dbGetQuery(p$con, sprintf("SELECT %s, (%s)::DOUBLE AS score, %s AS match_weight
      FROM %s x, %s y WHERE x.record_id = ? AND y.record_id = ?",
    paste(columns, collapse = ", "), score, if (is.null(scorer)) "NULL::DOUBLE" else match_weight_sql(scorer, scored, "x", "y"),
    sounds_sql(scored, table_a), sounds_sql(scored, table_b)), params = list(a, b))
  if (nrow(row) == 0) fz_abort("RECORD_NOT_FOUND", "No Record with that ID in the cleaned Dataset.")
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
  list(fields = fields, score = row$score, match_weight = row$match_weight)
}

#' Try a pair
#'
#' Scores Record `a` of Dataset A against Record `b` of Dataset B (both of the
#' one Dataset when deduplicating) under fuzzy `settings`, which need not be
#' saved: to see what a change to the comparisons, weights, thresholds or
#' hard rules would do before running. Needs Cleaning applied, not a run.
#' Exact rules are not tried.
#'
#' @inheritParams fz_pair_details
#' @param a,b Record IDs.
#' @param settings Fuzzy settings, as [fz_fuzzy_settings()] returns them; by
#'   default the saved ones.
#' @return A list: `fields` (as in [fz_pair_details()]), `score` (0-100, `NA`
#'   when no Field could be compared), `match_weight` (under probabilistic
#'   scoring), `band` (from the Score and hard rules) and `vetoed`.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' trial <- fz_try_pair(p, 1, 1)
#' trial$fields[, c("field", "a", "b", "level")]
#' trial[c("score", "band")]
#' fz_close_project(p)
fz_try_pair <- function(p, a, b, settings = fz_fuzzy_settings(p)) {
  check_project(p)
  mapping <- applied_mapping(p)
  if (is.null(mapping)) fz_abort("CLEANING_NOT_APPLIED", "Apply Cleaning with fz_apply_cleaning() first.")
  if (is_panel(mapping$datasets)) fz_abort("NOT_YET_FOR_PANELS", "Trying a pair is not supported for Panels yet.")
  if (is.null(settings)) fz_abort("NO_FUZZY_SETTINGS", "Save fuzzy settings with fz_save_fuzzy_settings() first.")
  settings <- unclass(settings)
  ids <- mapping_ids(mapping$datasets)
  tables <- clean_table(c(ids[1], ids[length(ids)]))
  compared <- compare_pair(p, settings, mapping, tables[1], a, tables[2], b)
  vetoed <- isTRUE(query_value(p$con, sprintf("SELECT coalesce(%s, FALSE) FROM %s x, %s y
      WHERE x.record_id = ? AND y.record_id = ?", vetoed_sql(settings, "x", "y"), tables[1], tables[2]), list(a, b)))
  score <- compared$score
  band <- if (vetoed || is.na(score)) "nonMatch" else if (score >= settings$upperThreshold) "match"
    else if (score >= settings$lowerThreshold) "review" else "nonMatch"
  list(fields = compared$fields, score = score, match_weight = compared$match_weight, band = band, vetoed = vetoed)
}
