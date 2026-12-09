# Moving the Band thresholds after a run (as the engine's thresholds.rs):
# counting what they would give, and applying them without re-scoring.

NO_SCORE_BIN <- -2L
VETOED_BIN <- -1L

#' Move the Band thresholds after a run
#'
#' `fz_band_counts()` counts how many of the last run's pairs each Band
#' would hold at other thresholds, without changing anything; one-to-one
#' linking is not applied, so Matches may be slightly over.
#' `fz_apply_thresholds()` re-bands the pairs at the new thresholds,
#' re-applies one-to-one linking, rebuilds the Match groups and saves the
#' thresholds to the fuzzy settings, so the results stay up to date. Neither
#' scores pairs again, so `lower` cannot go below the score pairs were kept
#' from.
#'
#' @inheritParams fz_close_project
#' @param upper,lower Scores from 0 to 100: Match from `upper`, Review from `lower`.
#' @return `fz_band_counts()`: a list of `matched`, `review` and `nonMatch`.
#'   `fz_apply_thresholds()`: `p`, invisibly.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' fz_band_counts(p, upper = 90, lower = 60)
#' fz_apply_thresholds(p, upper = 90, lower = 60)
#' fz_close_project(p)
fz_band_counts <- function(p, upper, lower) {
  check_project(p)
  fuzzy <- fuzzy_run(p)
  check_thresholds(upper, lower, fuzzy$keepFrom)
  band_counts_at(p, upper, lower, fuzzy$keepFrom)
}

#' @rdname fz_band_counts
#' @export
fz_apply_thresholds <- function(p, upper, lower) {
  check_project(p)
  check_thresholds(upper, lower, fuzzy_run(p)$keepFrom)
  rebuild_groups(p, c(upper, lower), TRUE)
}

# The fuzzy settings the last run ran with.
fuzzy_run <- function(p) {
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(inputs)) fz_abort("MATCHING_NOT_RUN", "Run matching first.")
  fuzzy <- from_json(inputs)$fuzzy
  if (is.null(fuzzy)) fz_abort("NO_FUZZY_SETTINGS", "Set up fuzzy matching first.")
  fuzzy
}

# Refuses thresholds that are crossed, over 100, or below the floor.
check_thresholds <- function(upper, lower, keep_from) {
  whole <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0 && x == trunc(x)
  if (!whole(upper) || !whole(lower) || upper > 100 || lower > upper) {
    fz_abort("SETTINGS_INVALID", "These matching settings are not valid; check Fields, weights and thresholds.")
  }
  if (lower < keep_from) {
    fz_abort("BELOW_FLOOR", "That threshold is below the score pairs were kept from. Lower the floor and run again.")
  }
}

band_counts_at <- function(p, upper, lower, keep_from) {
  bands <- DBI::dbGetQuery(p$con, "SELECT bin, ruled, vetoed, pairs FROM pair_bands")
  band <- ifelse(bands$vetoed, "nonMatch", ifelse(bands$ruled | bands$bin >= upper, "matched",
    ifelse(bands$bin >= lower, "review", "nonMatch")))
  count <- function(b) sum(as.numeric(bands$pairs[band == b]))
  list(matched = count("matched"), review = count("review"), nonMatch = count("nonMatch") + pairs_not_kept(p, keep_from, bands))
}

# Scored pairs the last run counted but did not keep: below the floor, or
# vetoed below it.
pairs_not_kept <- function(p, keep_from, bands) {
  histogram <- DBI::dbGetQuery(p$con, "SELECT bin, pairs FROM score_histogram")
  below <- sum(as.numeric(histogram$pairs[histogram$bin >= 0 & histogram$bin < keep_from]))
  vetoed <- sum(as.numeric(histogram$pairs[histogram$bin == VETOED_BIN]))
  kept_vetoed <- sum(as.numeric(bands$pairs[bands$vetoed]))
  kept_below <- sum(as.numeric(bands$pairs[!bands$vetoed & bands$bin != NO_SCORE_BIN & bands$bin < keep_from]))
  max(below - kept_below, 0) + max(vetoed - kept_vetoed, 0)
}

# Rebuilds the last run's Match groups and summary from its kept pairs and
# the current Verdicts. With `thresholds` (upper, lower) the pairs are
# re-banded and one-to-one linking re-applied; `save` keeps them as the
# settings' and the run's thresholds.
rebuild_groups <- function(p, thresholds, save) {
  inputs <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))
  datasets <- inputs$cleaning$datasets
  fuzzy <- inputs$fuzzy
  summary <- fz_matching_summary(p)
  band <- if (is.null(thresholds)) "band" else band_sql(thresholds[1], thresholds[2])
  # One-to-one linking changes Bands pair by pair, so it works over, and
  # stores, every pair. Otherwise only pairs that can be linked are staged,
  # and only the pairs whose Band or link changed are updated.
  whole <- !is.null(thresholds) && isTRUE(fuzzy$oneToOne) && identical(datasets$mode, "link")
  on.exit(drop_temp_tables(p, RUN_TEMP_TABLES), add = TRUE)
  if (whole) {
    DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS
        SELECT p.a, p.b, p.rules, p.score, p.levels, p.vetoed, %s AS band, p.blocks,
               p.dataset_a, p.dataset_b, p.lost_one_to_one, v.verdict
        FROM match_pairs p %s", band, run_verdict_join(datasets)))
    keep_best_matches(p)
  } else {
    DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS
        SELECT p.a, p.b, p.dataset_a, p.dataset_b, %s AS band, v.verdict
        FROM match_pairs p %s
        WHERE (%s) = 'match' OR v.verdict = 'matched'", band, run_verdict_join(datasets), band))
  }
  stage_groups(p, datasets)
  figures <- group_figures(p, datasets)
  summary[names(figures)] <- figures
  if (whole) {
    counts <- DBI::dbGetQuery(p$con, "SELECT count(*) FILTER (WHERE band = 'match') AS matched,
        count(*) FILTER (WHERE band = 'review') AS review, count(*) FILTER (WHERE band = 'nonMatch') AS non_match
      FROM pair_stage")
    summary$bands <- list(matched = counts$matched, review = counts$review,
      nonMatch = counts$non_match + pairs_not_kept(p, fuzzy$keepFrom, DBI::dbGetQuery(p$con, "SELECT * FROM pair_bands")))
  } else if (!is.null(thresholds) && !is.null(fuzzy)) {
    summary$bands <- band_counts_at(p, thresholds[1], thresholds[2], fuzzy$keepFrom)
  }
  settings <- NULL
  if (save && !is.null(thresholds) && !is.null(fuzzy)) {
    settings <- fz_fuzzy_settings(p) %||% fuzzy
    settings$upperThreshold <- inputs$fuzzy$upperThreshold <- as.integer(thresholds[1])
    settings$lowerThreshold <- inputs$fuzzy$lowerThreshold <- as.integer(thresholds[2])
  }
  linked <- sprintf("SELECT 1 FROM (SELECT * FROM pair_stage WHERE %s) s
      WHERE s.a = match_pairs.a AND s.b = match_pairs.b
        AND s.dataset_a IS NOT DISTINCT FROM match_pairs.dataset_a
        AND s.dataset_b IS NOT DISTINCT FROM match_pairs.dataset_b", LINKED_SQL)
  store <- if (whole) c(STORE_PAIRS_SQL, PAIR_BANDS_SQL) else c(
    if (!is.null(thresholds)) sprintf("UPDATE match_pairs SET band = %s WHERE band <> %s", band, band),
    sprintf("UPDATE match_pairs SET linked = FALSE WHERE linked AND NOT EXISTS (%s)", linked),
    sprintf("UPDATE match_pairs SET linked = TRUE WHERE NOT linked AND EXISTS (%s)", linked))
  in_transaction(p, {
    for (sql in c(store, REVIEW_PAIRS_SQL,
      "DELETE FROM group_members",
      "INSERT INTO group_members SELECT side, record_id, group_id FROM group_stage",
      group_summary_sql(datasets))) {
      DBI::dbExecute(p$con, sql)
    }
    assign_panel_ids(p, datasets)
    link_households(p, datasets, household_plan(p, inputs$cleaning, fuzzy))
    for (sql in c(
      sprintf("UPDATE verdicts SET grouped = verdict WHERE %s", run_decided_on(datasets)),
      sprintf("DELETE FROM verdicts WHERE %s AND verdict IS NULL", run_decided_on(datasets)))) {
      DBI::dbExecute(p$con, sql)
    }
    if (!is.null(settings)) write_fuzzy(p, settings)
    DBI::dbExecute(p$con, "UPDATE matching_run SET inputs = ?, summary = ?",
      params = list(to_json(inputs), to_json(summary)))
  })
  invisible(p)
}
