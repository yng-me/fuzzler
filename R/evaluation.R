# Labels and Evaluation (as the engine's labels.rs and evaluation.rs): pairs
# someone already knows are, or are not, the same, and how well the last
# run's Bands agree with them and with Verdicts. Labels never change a Band
# or Match group.

# Flags read as a match, and as a non-match, ignoring case.
MATCH_FLAGS <- "['1', 'true', 'yes', 'y', 'match', 'matched']"
NON_MATCH_FLAGS <- "['0', 'false', 'no', 'n', 'non-match', 'nonmatch', 'no match', 'unmatched']"
# At most this many false positives, and false negatives, are sampled.
EVALUATION_SAMPLES <- 50

#' Import Labels
#'
#' Replaces the Labels of the Mapping's Datasets with those in the CSV file
#' at `path`, which has columns `a`, `b` and `match`. `a` and `b` name a
#' Record of Dataset A and of Dataset B (both of the one Dataset when
#' deduplicating) by its Source ID, a composite one's parts joined with
#' `" · "`, or by Record ID when the Dataset has no Source ID. `match` is
#' a yes (`1`, `true`, `yes`, `y`, `match`, `matched`) or a no (`0`, `false`,
#' `no`, `n`, `non-match`, `nonmatch`, `no match`, `unmatched`). When a pair
#' is listed more than once, its last row counts. Labels are used only by
#' [fz_evaluate()].
#'
#' @inheritParams fz_close_project
#' @param path A CSV file.
#' @return A list of counts: `labels` (distinct pairs now labelled),
#'   `records_not_found` (rows naming a Record not in the Dataset) and
#'   `invalid_rows` (rows whose flag is unclear, or pairing a Record with
#'   itself).
#' @export
fz_import_labels <- function(p, path) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  read <- sprintf("read_csv(%s, header = true, all_varchar = true)", sql_path(path))
  columns <- tolower(names(DBI::dbGetQuery(p$con, sprintf("SELECT * FROM %s LIMIT 0", read))))
  if (!all(c("a", "b", "match") %in% columns)) {
    fz_abort("LABELS_INVALID", "A labels file needs columns a, b and match.")
  }
  ids <- mapping_ids(mapping$datasets)
  pairing <- if (length(ids) > 1) ids else c(ids, ids)
  dedupe <- length(ids) == 1
  flag <- sprintf("CASE WHEN list_contains(%s, lower(trim(l.match))) THEN TRUE
                  WHEN list_contains(%s, lower(trim(l.match))) THEN FALSE END", MATCH_FLAGS, NON_MATCH_FLAGS)
  # DuckDB's least and greatest skip NULLs, so an unknown Record must stay NULL.
  first <- if (dedupe) "if(y.record_id IS NULL, NULL, least(x.record_id, y.record_id))" else "x.record_id"
  second <- if (dedupe) "if(x.record_id IS NULL, NULL, greatest(x.record_id, y.record_id))" else "y.record_id"
  on.exit(drop_temp_tables(p, "label_rows"), add = TRUE)
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE label_rows AS
      SELECT row_number() OVER () AS row, %s AS dataset_a, %s AS dataset_b,
             %s AS a, %s AS b, %s AS is_match,
             coalesce(x.record_id = y.record_id, FALSE) AS bad
      FROM %s l
      LEFT JOIN (%s) x ON x.k = trim(l.a)
      LEFT JOIN (%s) y ON y.k = trim(l.b)",
    pairing[1], pairing[2], first, second, flag, read, record_keys(p, pairing[1]), record_keys(p, pairing[2])))
  counts <- DBI::dbGetQuery(p$con, "SELECT
      count(*) FILTER (WHERE is_match IS NOT NULL AND NOT bad AND (a IS NULL OR b IS NULL)) AS records_not_found,
      count(*) FILTER (WHERE is_match IS NULL OR bad) AS invalid_rows
    FROM label_rows")
  mine <- decided_on(pairing)
  in_transaction(p, {
    DBI::dbExecute(p$con, sprintf("DELETE FROM labels WHERE %s", mine))
    DBI::dbExecute(p$con, "INSERT INTO labels
        SELECT dataset_a, dataset_b, a, b, arg_max(is_match, row) FROM label_rows
        WHERE is_match IS NOT NULL AND NOT bad AND a IS NOT NULL AND b IS NOT NULL
        GROUP BY dataset_a, dataset_b, a, b")
  })
  list(labels = query_value(p$con, sprintf("SELECT count(*) FROM labels WHERE %s", mine)),
    records_not_found = counts$records_not_found, invalid_rows = counts$invalid_rows)
}

# SQL selecting each Record of Dataset `id` once, as `record_id` with the key
# Labels name it by, `k`. A Source ID shared by several Records names the first.
record_keys <- function(p, id) {
  source_id <- jsonlite::fromJSON(query_value(p$con, "SELECT source_id_columns FROM datasets WHERE id = ?", list(id)))
  key <- if (length(source_id) == 0) "CAST(record_id AS VARCHAR)"
    else sprintf("concat_ws(' \u00b7 ', %s)", paste(sprintf("trim(CAST(%s AS VARCHAR))", sql_identifier(source_id)), collapse = ", "))
  sprintf("SELECT %s AS k, min(record_id) AS record_id FROM %s GROUP BY k", key, raw_table(id))
}

#' Evaluate matching against Labels
#'
#' Measures the last fuzzy run's Bands, as if its thresholds were `upper`
#' and `lower`, against the Labels from [fz_import_labels()] and the pairs
#' judged Matched or Unmatched. Where a Verdict and a Label disagree, the
#' Label wins. Verdicts are not predictions: a pair is predicted by its Band
#' alone. A labelled match that blocking never paired is a false negative.
#'
#' @inheritParams fz_close_project
#' @param upper,lower Thresholds to evaluate at; by default the last run's.
#' @return A list: `labels` (counts `imported`, `verdicts` and `conflicts`),
#'   `true_positives`, `false_positives`, `false_negatives`,
#'   `true_negatives`, `in_review`, `missed_by_blocking`, `precision`,
#'   `recall` and `f1` (`NA` when undefined), `curve` (precision and recall
#'   at each Match threshold from 0 to 100), and up to 50 sample
#'   `false_positive_pairs` (highest Score first) and `false_negative_pairs`
#'   (lowest first).
#' @export
fz_evaluate <- function(p, upper = NULL, lower = NULL) {
  check_project(p)
  fuzzy <- fuzzy_run(p)
  upper <- upper %||% fuzzy$upperThreshold
  lower <- lower %||% fuzzy$lowerThreshold
  check_thresholds(upper, lower, fuzzy$keepFrom)
  pairing <- run_pairing(p)
  mine <- decided_on(pairing)
  mapping <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))$cleaning
  labels <- sprintf("SELECT coalesce(i.dataset_a, j.dataset_a) AS dataset_a,
            coalesce(i.dataset_b, j.dataset_b) AS dataset_b,
            coalesce(i.a, j.a) AS a, coalesce(i.b, j.b) AS b,
            coalesce(i.is_match, j.is_match) AS is_match,
            i.is_match IS NOT NULL AS imported, j.is_match IS NOT NULL AS judged,
            coalesce(i.is_match <> j.is_match, FALSE) AS conflict
     FROM (SELECT dataset_a, dataset_b, a, b, is_match FROM labels WHERE %s) i
     FULL JOIN (SELECT dataset_a, dataset_b, a, b, verdict = 'matched' AS is_match
                FROM verdicts WHERE %s AND verdict IN ('matched', 'unmatched')) j
       ON i.dataset_a = j.dataset_a AND i.dataset_b = j.dataset_b AND i.a = j.a AND i.b = j.b", mine, mine)
  label_counts <- DBI::dbGetQuery(p$con, sprintf("SELECT count(*) FILTER (WHERE imported) AS imported,
      count(*) FILTER (WHERE judged) AS verdicts, count(*) FILTER (WHERE conflict) AS conflicts FROM (%s)", labels))

  # A pair the run did not keep was found if it shares a blocking key: it
  # then scored below the floor. With a Grid cell, a neighbour's key is in
  # the Record's nearby keys.
  blocking <- enabled_blocking(fuzzy)
  projected <- projected_fields(applied_mapping(p) %||% mapping)
  ids <- mapping_ids(mapping$datasets)
  on.exit(drop_temp_tables(p, c("labelled_pairs", "labelled", "metaphone_codes")), add = TRUE)
  prepare_double_metaphone(p, blocking, clean_table(ids))
  shares_key <- paste(c(vapply(blocking, function(rule) {
    theirs <- rule_key_sql(rule, "y", projected)
    nearby <- nearby_keys_sql(rule, "x", projected)
    if (is.null(nearby)) sprintf("(%s = %s)", rule_key_sql(rule, "x", projected), theirs)
    else sprintf("list_contains(%s, %s)", nearby, theirs)
  }, ""), "FALSE"), collapse = " OR ")
  # Only the Records labelled are read for their keys.
  cleaned <- function(end) paste(sprintf("SELECT %s AS dataset, * FROM %s
      WHERE record_id IN (SELECT %s FROM labelled_pairs WHERE dataset_%s = %s)",
    ids, clean_table(ids), end, end, ids), collapse = " UNION ALL BY NAME ")
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE labelled_pairs AS
      SELECT dataset_a, dataset_b, a, b, is_match FROM (%s)", labels))
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE labelled AS
      SELECT l.dataset_a, l.dataset_b, l.a, l.b, l.is_match, p.score,
             coalesce(len(p.rules) > 0, FALSE) AS by_rule,
             coalesce(p.vetoed, FALSE) AS vetoed,
             coalesce(len(p.rules) > 0 OR len(p.blocks) > 0, %s, FALSE) AS found,
             p.a IS NOT NULL AS kept,
             coalesce(p.lost_one_to_one, FALSE) AS lost
      FROM labelled_pairs l
      LEFT JOIN match_pairs p ON %s = l.dataset_a AND %s = l.dataset_b AND p.a = l.a AND p.b = l.b
      LEFT JOIN (%s) x ON x.dataset = l.dataset_a AND x.record_id = l.a
      LEFT JOIN (%s) y ON y.dataset = l.dataset_b AND y.record_id = l.b",
    shares_key, pairing[1], pairing[2], cleaned("a"), cleaned("b")))

  # A labelled pair's Band: a Non-match when nothing found it or a hard rule
  # vetoed it, Review when it lost one-to-one, else as the run bands pairs.
  band <- sprintf("CASE WHEN NOT found OR vetoed THEN 'nonMatch' WHEN lost THEN 'review'
      WHEN by_rule OR score >= %d THEN 'match' WHEN score >= %d THEN 'review' ELSE 'nonMatch' END",
    as.integer(upper), as.integer(lower))
  counts <- DBI::dbGetQuery(p$con, sprintf("SELECT
        count(*) FILTER (WHERE is_match AND band = 'match') AS tp,
        count(*) FILTER (WHERE NOT is_match AND band = 'match') AS fp,
        count(*) FILTER (WHERE is_match AND band <> 'match') AS fn,
        count(*) FILTER (WHERE NOT is_match AND band <> 'match') AS tn,
        count(*) FILTER (WHERE band = 'review') AS in_review,
        count(*) FILTER (WHERE is_match AND NOT found) AS missed
      FROM (SELECT *, %s AS band FROM labelled)", band))

  # A pair is a Match at every threshold up to its highest: its Score rounded
  # down, any threshold when an Exact rule holds, none when nothing found it,
  # a hard rule vetoed it, or it lost one-to-one.
  highest <- DBI::dbGetQuery(p$con, "SELECT is_match,
      CASE WHEN NOT found OR vetoed OR lost THEN -1 WHEN by_rule THEN 100 WHEN score IS NULL THEN -1
           ELSE least(100, greatest(-1, floor(score)))::INTEGER END AS highest,
      count(*) AS n
    FROM labelled GROUP BY ALL")
  at_or_above <- function(is_match) {
    rows <- highest[highest$is_match == is_match & highest$highest >= 0, ]
    rev(cumsum(rev(vapply(0:100, function(t) sum(as.numeric(rows$n[rows$highest == t])), 0))))
  }
  tp_at <- at_or_above(TRUE)
  fp_at <- at_or_above(FALSE)
  matches <- sum(as.numeric(highest$n[highest$is_match]))
  curve <- data.frame(threshold = 0:100, precision = share(tp_at, tp_at + fp_at), recall = share(tp_at, matches))

  samples <- function(wrong, order) {
    DBI::dbGetQuery(p$con, sprintf("SELECT a, b, score, band, NOT found AS missed_by_blocking, kept
        FROM (SELECT *, %s AS band FROM labelled) WHERE %s
        ORDER BY coalesce(score, '-infinity'::DOUBLE) %s, a, b, dataset_a, dataset_b LIMIT %d",
      band, wrong, order, EVALUATION_SAMPLES))
  }
  c(list(labels = as.list(label_counts)),
    list(true_positives = counts$tp, false_positives = counts$fp, false_negatives = counts$fn,
      true_negatives = counts$tn, in_review = counts$in_review, missed_by_blocking = counts$missed),
    rates(counts$tp, counts$fp, counts$fn),
    list(curve = curve,
      false_positive_pairs = samples("NOT is_match AND band = 'match'", "DESC"),
      false_negative_pairs = samples("is_match AND band <> 'match'", "ASC")))
}

# part / whole, NA where whole is 0.
share <- function(part, whole) {
  out <- part / whole
  out[rep_len(whole, length(out)) == 0] <- NA_real_
  out
}

# Precision, recall and F1 from true positives, false positives and false negatives.
rates <- function(tp, fp, fn) {
  precision <- share(tp, tp + fp)
  recall <- share(tp, tp + fn)
  f1 <- if (!is.na(precision) && !is.na(recall) && precision + recall > 0) 2 * precision * recall / (precision + recall) else NA_real_
  list(precision = precision, recall = recall, f1 = f1)
}
