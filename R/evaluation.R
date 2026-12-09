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
#' A Panel's file also has columns `wave_a` and `wave_b`, naming each
#' Record's Wave by its Dataset's name or its reference date
#' (`"YYYY-MM-DD"`); a pair is kept earlier Wave first, and one naming no
#' Wave, or one Wave twice, is invalid.
#'
#' @inheritParams fz_close_project
#' @param path A CSV file.
#' @return A list of counts: `labels` (distinct pairs now labelled),
#'   `records_not_found` (rows naming a Record not in the Dataset) and
#'   `invalid_rows` (rows whose flag is unclear, or pairing a Record with
#'   itself).
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' fz_set_source_id(p, "clinic", "patient_id")
#' fz_set_source_id(p, "registry", "registry_ref")
#' labels <- tempfile(fileext = ".csv")
#' writeLines(c("a,b,match", "P-0009,R-107,yes", "P-0011,R-109,yes", "P-0010,R-100,no"), labels)
#' fz_import_labels(p, labels)
#' e <- fz_evaluate(p)
#' e[c("true_positives", "false_positives", "precision", "recall")]
#' e$false_positive_pairs
#' fz_close_project(p)
fz_import_labels <- function(p, path) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  read <- sprintf("read_csv(%s, header = true, all_varchar = true)", sql_path(path))
  columns <- tolower(names(DBI::dbGetQuery(p$con, sprintf("SELECT * FROM %s LIMIT 0", read))))
  if (!all(c("a", "b", "match") %in% columns)) {
    fz_abort("LABELS_INVALID", "A labels file needs columns a, b and match.")
  }
  flag <- sprintf("CASE WHEN list_contains(%s, lower(trim(l.match))) THEN TRUE
                  WHEN list_contains(%s, lower(trim(l.match))) THEN FALSE END", MATCH_FLAGS, NON_MATCH_FLAGS)
  on.exit(drop_temp_tables(p, "label_rows"), add = TRUE)
  datasets <- mapping$datasets
  rows <- if (is_panel(datasets)) {
    if (!all(c("wave_a", "wave_b") %in% columns)) {
      fz_abort("LABELS_INVALID", "A Panel's labels file needs columns a, b, match, wave_a and wave_b.")
    }
    # A Wave is named by its Dataset's name or its reference date.
    all <- fz_datasets(p)
    names <- unlist(lapply(seq_along(datasets$waves), function(i) {
      w <- datasets$waves[[i]]
      sprintf("(%s, %s, %d)", sql_string(c(tolower(all$name[all$id == w$dataset]), w$referenceDate)), w$dataset, i - 1L)
    }))
    keys <- vapply(datasets$waves, function(w) sprintf("SELECT %s AS dataset, k, record_id FROM (%s)", w$dataset,
      record_keys(p, w$dataset)), "")
    # Each row as the pair it names, earlier Wave first, and bad when it
    # names one Wave twice or no Wave at all.
    sprintf("WITH waves AS (SELECT DISTINCT * FROM (VALUES %s) AS w(k, dataset, pos)),
          keys AS (%s),
          rows AS (
              SELECT row_number() OVER () AS row, wa.dataset AS da, wa.pos AS pa,
                     wb.dataset AS db, wb.pos AS pb,
                     x.record_id AS xa, y.record_id AS yb, %s AS is_match
              FROM %s l
              LEFT JOIN waves wa ON wa.k = lower(trim(l.wave_a))
              LEFT JOIN waves wb ON wb.k = lower(trim(l.wave_b))
              LEFT JOIN keys x ON x.dataset = wa.dataset AND x.k = trim(l.a)
              LEFT JOIN keys y ON y.dataset = wb.dataset AND y.k = trim(l.b)
          )
     SELECT row, if(pa < pb, da, db) AS dataset_a, if(pa < pb, db, da) AS dataset_b,
            if(pa < pb, xa, yb) AS a, if(pa < pb, yb, xa) AS b, is_match,
            coalesce(pa = pb, TRUE) AS bad
     FROM rows", paste(names, collapse = ", "), paste(keys, collapse = " UNION ALL "), flag, read)
  } else {
    pairing <- pairing_of(datasets)
    dedupe <- identical(datasets$mode, "dedupe")
    # DuckDB's least and greatest skip NULLs, so an unknown Record must stay NULL.
    first <- if (dedupe) "if(y.record_id IS NULL, NULL, least(x.record_id, y.record_id))" else "x.record_id"
    second <- if (dedupe) "if(x.record_id IS NULL, NULL, greatest(x.record_id, y.record_id))" else "y.record_id"
    sprintf("SELECT row_number() OVER () AS row, %s AS dataset_a, %s AS dataset_b,
             %s AS a, %s AS b, %s AS is_match,
             coalesce(x.record_id = y.record_id, FALSE) AS bad
      FROM %s l
      LEFT JOIN (%s) x ON x.k = trim(l.a)
      LEFT JOIN (%s) y ON y.k = trim(l.b)",
      pairing[1], pairing[2], first, second, flag, read, record_keys(p, pairing[1]), record_keys(p, pairing[2]))
  }
  DBI::dbExecute(p$con, paste("CREATE OR REPLACE TEMP TABLE label_rows AS", rows))
  counts <- DBI::dbGetQuery(p$con, "SELECT
      count(*) FILTER (WHERE is_match IS NOT NULL AND NOT bad AND (a IS NULL OR b IS NULL)) AS records_not_found,
      count(*) FILTER (WHERE is_match IS NULL OR bad) AS invalid_rows
    FROM label_rows")
  mine <- run_decided_on(datasets)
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
#'
#'   In a Panel, a Label between Waves the run never compared directly is
#'   judged by whether both Records share a Panel ID, and is left out of the
#'   curve; the samples name each pair's Datasets; and `wave_pairs` gives
#'   the figures per pair of Waves, nearest first, then those judged by
#'   Panel ID (with no Datasets).
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' fz_set_source_id(p, "clinic", "patient_id")
#' fz_set_source_id(p, "registry", "registry_ref")
#' labels <- tempfile(fileext = ".csv")
#' writeLines(c("a,b,match", "P-0009,R-107,yes", "P-0011,R-109,yes", "P-0010,R-100,no"), labels)
#' fz_import_labels(p, labels)
#' # a stricter upper threshold sends the 90-point false positive to review
#' e <- fz_evaluate(p, upper = 95, lower = 60)
#' e[c("true_positives", "false_positives", "precision", "recall")]
#' fz_close_project(p)
fz_evaluate <- function(p, upper = NULL, lower = NULL) {
  check_project(p)
  fuzzy <- fuzzy_run(p)
  upper <- upper %||% fuzzy$upperThreshold
  lower <- lower %||% fuzzy$lowerThreshold
  check_thresholds(upper, lower, fuzzy$keepFrom)
  mapping <- from_json(query_value(p$con, "SELECT inputs FROM matching_run"))$cleaning
  datasets <- mapping$datasets
  panel <- is_panel(datasets)
  mine <- run_decided_on(datasets)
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
  ids <- dataset_ids(datasets)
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
  # Outside a Panel a run's pairs name no Datasets: they are its two.
  pair <- if (panel) c("p.dataset_a", "p.dataset_b") else pairing_of(datasets)
  # A Panel compares neighbouring Waves, and in the gap pass a few pairs
  # further apart: a Label between Waves further apart that the run did not
  # keep is judged by whether its Records share a Panel ID.
  wave_a <- if (panel) wave_position_sql(datasets, "l.dataset_a") else "NULL"
  wave_b <- if (panel) wave_position_sql(datasets, "l.dataset_b") else "NULL"
  direct <- if (panel) sprintf("(p.a IS NOT NULL OR %s - %s = 1)", wave_b, wave_a) else "TRUE"
  same_member <- if (panel) "coalesce(ga.group_id = gb.group_id, FALSE)" else "FALSE"
  members <- if (panel) sprintf("LEFT JOIN group_members ga ON ga.side = %s AND ga.record_id = l.a
      LEFT JOIN group_members gb ON gb.side = %s AND gb.record_id = l.b", wave_a, wave_b) else ""
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE labelled_pairs AS
      SELECT dataset_a, dataset_b, a, b, is_match FROM (%s)", labels))
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE labelled AS
      SELECT l.dataset_a, l.dataset_b, l.a, l.b, l.is_match, p.score,
             coalesce(len(p.rules) > 0, FALSE) AS by_rule,
             coalesce(p.vetoed, FALSE) AS vetoed,
             coalesce(len(p.rules) > 0 OR len(p.blocks) > 0, %s, FALSE) AS found,
             p.a IS NOT NULL AS kept,
             coalesce(p.lost_one_to_one, FALSE) AS lost,
             %s AS direct, %s AS same_member, %s AS wave_a, %s AS wave_b
      FROM labelled_pairs l
      LEFT JOIN match_pairs p ON %s = l.dataset_a AND %s = l.dataset_b AND p.a = l.a AND p.b = l.b
      LEFT JOIN (%s) x ON x.dataset = l.dataset_a AND x.record_id = l.a
      LEFT JOIN (%s) y ON y.dataset = l.dataset_b AND y.record_id = l.b
      %s",
    shares_key, direct, same_member, wave_a, wave_b, pair[1], pair[2], cleaned("a"), cleaned("b"), members))

  # A labelled pair's Band: a Non-match when nothing found it or a hard rule
  # vetoed it, Review when it lost one-to-one, else as the run bands pairs.
  band <- sprintf("CASE WHEN NOT direct THEN if(same_member, 'match', 'nonMatch')
      WHEN NOT found OR vetoed THEN 'nonMatch' WHEN lost THEN 'review'
      WHEN by_rule OR score >= %d THEN 'match' WHEN score >= %d THEN 'review' ELSE 'nonMatch' END",
    as.integer(upper), as.integer(lower))
  counts <- DBI::dbGetQuery(p$con, sprintf("SELECT
        count(*) FILTER (WHERE is_match AND band = 'match') AS tp,
        count(*) FILTER (WHERE NOT is_match AND band = 'match') AS fp,
        count(*) FILTER (WHERE is_match AND band <> 'match') AS fn,
        count(*) FILTER (WHERE NOT is_match AND band <> 'match') AS tn,
        count(*) FILTER (WHERE band = 'review') AS in_review,
        count(*) FILTER (WHERE is_match AND direct AND NOT found) AS missed
      FROM (SELECT *, %s AS band FROM labelled)", band))

  # A pair is a Match at every threshold up to its highest: its Score rounded
  # down, any threshold when an Exact rule holds, none when nothing found it,
  # a hard rule vetoed it, or it lost one-to-one.
  highest <- DBI::dbGetQuery(p$con, "SELECT is_match,
      CASE WHEN NOT found OR vetoed OR lost THEN -1 WHEN by_rule THEN 100 WHEN score IS NULL THEN -1
           ELSE least(100, greatest(-1, floor(score)))::INTEGER END AS highest,
      count(*) AS n
    FROM labelled WHERE direct GROUP BY ALL")
  at_or_above <- function(is_match) {
    rows <- highest[highest$is_match == is_match & highest$highest >= 0, ]
    rev(cumsum(rev(vapply(0:100, function(t) sum(as.numeric(rows$n[rows$highest == t])), 0))))
  }
  tp_at <- at_or_above(TRUE)
  fp_at <- at_or_above(FALSE)
  # The curve is of the Labels with a Score to move a threshold over.
  matches <- sum(as.numeric(highest$n[highest$is_match]))
  curve <- data.frame(threshold = 0:100, precision = share(tp_at, tp_at + fp_at), recall = share(tp_at, matches))

  samples <- function(wrong, order) {
    DBI::dbGetQuery(p$con, sprintf("SELECT %sa, b, score, band, direct AND NOT found AS missed_by_blocking, kept
        FROM (SELECT *, %s AS band FROM labelled) WHERE %s
        ORDER BY coalesce(score, '-infinity'::DOUBLE) %s, a, b, dataset_a, dataset_b LIMIT %d",
      if (panel) "dataset_a, dataset_b, " else "", band, wrong, order, EVALUATION_SAMPLES))
  }
  wave_pairs <- if (panel) {
    figures <- DBI::dbGetQuery(p$con, sprintf("SELECT if(direct, dataset_a, NULL) AS dataset_a,
          if(direct, dataset_b, NULL) AS dataset_b, direct AND wave_b - wave_a > 1 AS across_gap, count(*) AS labels,
          count(*) FILTER (WHERE is_match AND band = 'match') AS true_positives,
          count(*) FILTER (WHERE NOT is_match AND band = 'match') AS false_positives,
          count(*) FILTER (WHERE is_match AND band <> 'match') AS false_negatives,
          count(*) FILTER (WHERE NOT is_match AND band <> 'match') AS true_negatives
        FROM (SELECT *, %s AS band FROM labelled) GROUP BY 1, 2, 3
        ORDER BY bool_or(NOT direct), min(wave_b - wave_a), min(wave_a)", band))
    figures$precision <- share(figures$true_positives, figures$true_positives + figures$false_positives)
    figures$recall <- share(figures$true_positives, figures$true_positives + figures$false_negatives)
    figures$f1 <- ifelse(!is.na(figures$precision) & !is.na(figures$recall) & figures$precision + figures$recall > 0,
      2 * figures$precision * figures$recall / (figures$precision + figures$recall), NA_real_)
    figures
  }
  c(list(labels = as.list(label_counts)),
    list(true_positives = counts$tp, false_positives = counts$fp, false_negatives = counts$fn,
      true_negatives = counts$tn, in_review = counts$in_review, missed_by_blocking = counts$missed),
    rates(counts$tp, counts$fp, counts$fn),
    list(curve = curve,
      false_positive_pairs = samples("NOT is_match AND band = 'match'", "DESC"),
      false_negative_pairs = samples("is_match AND band <> 'match'", "ASC")),
    if (panel) list(wave_pairs = wave_pairs))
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
