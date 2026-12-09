# A matching run (as the engine's exact.rs run_matching, groups.rs and the
# pairs the run keeps from pairs.rs and review.rs).

SIDE_B_OFFSET <- "1099511627776" # 1 << 40, kept as text: R's doubles print it in full only this way.

LINKED_SQL <- "(coalesce(verdict, '') = 'matched' OR (band = 'match' AND coalesce(verdict, '') <> 'unmatched'))"

STORE_PAIRS_SQL <- c("DELETE FROM match_pairs",
  "INSERT INTO match_pairs (a, b, rules, score, levels, vetoed, band, blocks, linked,
                            dataset_a, dataset_b, lost_one_to_one)
   SELECT a, b, rules, score, levels, vetoed, band, blocks,
          (coalesce(verdict, '') = 'matched' OR (band = 'match' AND coalesce(verdict, '') <> 'unmatched')),
          dataset_a, dataset_b, lost_one_to_one
   FROM pair_stage")

REVIEW_PAIRS_SQL <- c("DELETE FROM review_pairs",
  "INSERT INTO review_pairs
   SELECT a, b, rules, score, levels, vetoed, band, blocks, linked, dataset_a, dataset_b, lost_one_to_one
   FROM match_pairs WHERE band = 'review'")

PAIR_BANDS_SQL <- c("DELETE FROM pair_bands",
  "INSERT INTO pair_bands
   SELECT coalesce(floor(score)::INTEGER, -2), len(rules) > 0, vetoed, count(*)::UBIGINT
   FROM match_pairs GROUP BY 1, 2, 3")

RUN_TEMP_TABLES <- c("exact_stage", "group_stage", "candidate_stage", "pairs", "exact", "scored_stage",
  "histogram_stage", "pair_stage", "block_x", "block_y", "block_common", "kept_pairs", "group_labels",
  "group_next", "group_edges", "exact_x", "exact_y", "exact_common", "reviewed", "unfound",
  "link_counts", "run_counts", "block_near", "score_cp", "pair_blocks", "metaphone_codes", "panel_pairs",
  "panel_counts", "gap_left", "gap_right", "run_links", "run_link_pairs", "run_link_counts")

#' Run matching
#'
#' Finds every pair of Records that a switched-on Exact rule matches,
#' classifies them, builds the Match groups and stores the result, replacing
#' the last run's. Cleaning must be applied and up to date first. Pairs with a
#' Verdict are always kept, so their Verdicts still apply. A Panel keeps each
#' link between two Waves whose Records and settings have not changed since
#' the last run (by R or the app), and links only the rest again.
#'
#' `fz_matching_status()` says whether the stored result matches the current
#' rules, settings and Cleaning. `fz_matching_summary()` gives the last run's
#' key figures.
#'
#' @inheritParams fz_close_project
#' @return `fz_run_matching()`: `p`, invisibly. `fz_matching_status()`: one of
#'   `"not_run"`, `"up_to_date"` or `"out_of_date"`. `fz_matching_summary()`:
#'   a list as the app stores it, or `NULL` before any run.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' fz_matching_status(p)
#' fz_matching_summary(p)$groups
#' fz_close_project(p)
fz_run_matching <- function(p) {
  check_project(p)
  started <- proc.time()[["elapsed"]]
  switch(fz_cleaning_status(p),
    not_applied = fz_abort("CLEANING_NOT_APPLIED", "Apply Cleaning with fz_apply_cleaning() first."),
    out_of_date = fz_abort("CLEANING_OUT_OF_DATE", "The Mapping changed since Cleaning was applied; run fz_apply_cleaning() again.")
  )
  mapping <- applied_mapping(p)
  datasets <- mapping$datasets
  panel <- identical(datasets$mode, "panel")
  rules <- Filter(function(r) isTRUE(r$enabled), stored_rules(p))
  fuzzy <- runnable_fuzzy(p, mapping)
  blocking <- if (!is.null(fuzzy)) enabled_blocking(fuzzy)
  if (length(rules) == 0 && is.null(fuzzy)) {
    fz_abort("NO_RULES", "Switch on an Exact rule, or set up fuzzy matching, before running.")
  }
  inputs <- to_json(run_inputs(p))
  plan <- list(rules = rules, fuzzy = fuzzy, blocking = blocking, mapping = mapping,
    limit = fz_match_settings(p)$commonValueLimit)
  stages <- list()
  stage <- function(name, rows, since, done = NULL) {
    stages[[length(stages) + 1]] <<- done %||% list(name = name, rows = rows, ms = round((proc.time()[["elapsed"]] - since) * 1000))
  }
  on.exit(drop_temp_tables(p, RUN_TEMP_TABLES), add = TRUE)
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)

  links <- NULL
  if (panel) {
    staged <- stage_panel(p, plan, datasets$waves, stage)
    skipped <- staged$skipped
    links <- staged$links
  } else {
    ids <- mapping_ids(datasets)
    right <- if (length(ids) > 1) clean_table(ids[2])
    skipped <- stage_link(p, plan, link_spec(clean_table(ids[1]), right, if (length(ids) > 1) ids else c(ids, ids)), stage)
    exec("CREATE OR REPLACE TEMP TABLE run_counts AS SELECT * FROM link_counts")
  }

  since <- proc.time()[["elapsed"]]
  stage_groups(p, datasets)
  stage("Grouping", query_value(p$con, "SELECT count(*) FROM group_stage"), since)
  summary <- staged_summary(p, rules, skipped, datasets)
  if (is.null(fuzzy)) {
    summary$bands$matched <- query_value(p$con, "SELECT count(*) FROM pair_stage")
  } else {
    summary <- add_fuzzy_summary(p, summary, blocking)
  }
  # A Blocking rule pairing each Record with very many others makes scoring slow.
  records <- sum(vapply(summary$records, `[[`, 0, "records"))
  for (s in stages) {
    per_record <- s$rows %/% max(records, 1)
    if (startsWith(s$name, "Blocking: ") && s$rows >= 10000 && per_record > 50) {
      summary$warnings[[length(summary$warnings) + 1]] <- list(kind = "manyPairs", stage = s$name, pairs = s$rows, perRecord = per_record)
    }
  }
  since <- proc.time()[["elapsed"]]
  kept <- query_value(p$con, "SELECT count(*) FROM pair_stage")
  in_transaction(p, {
    exec("DELETE FROM group_members",
      "INSERT INTO group_members SELECT side, record_id, group_id FROM group_stage",
      "DELETE FROM matching_run",
      STORE_PAIRS_SQL, PAIR_BANDS_SQL, REVIEW_PAIRS_SQL, group_summary_sql(datasets))
    assign_panel_ids(p, datasets)
    link_households(p, datasets, household_plan(p, mapping, fuzzy))
    exec(
      sprintf("UPDATE verdicts SET grouped = verdict WHERE %s", run_decided_on(datasets)),
      sprintf("DELETE FROM verdicts WHERE %s AND verdict IS NULL", run_decided_on(datasets)),
      "DELETE FROM score_histogram",
      if (!is.null(fuzzy)) "INSERT INTO score_histogram
         SELECT key::INTEGER, sum(n)::UBIGINT FROM run_counts WHERE kind = 'bin' GROUP BY key",
      "DELETE FROM panel_links", "DELETE FROM panel_link_pairs", "DELETE FROM panel_link_counts")
    # A Panel keeps its links for the next run; any other run has none.
    if (panel) exec("INSERT INTO panel_links SELECT link FROM run_links",
      "INSERT INTO panel_link_pairs SELECT * FROM run_link_pairs",
      "INSERT INTO panel_link_counts SELECT * FROM run_link_counts")
    stage("Saving", kept, since)
    if (panel) summary$panelLinks <- links
    summary$runTimeMs <- round((proc.time()[["elapsed"]] - started) * 1000)
    DBI::dbExecute(p$con, "INSERT INTO matching_run (inputs, summary) VALUES (?, ?)",
      params = list(inputs, to_json(summary)))
    save_stage_report(p, "matching", stages)
  })
  fz_message(sprintf("Matching found %s Match groups of two or more, holding %s records.",
    format(summary$groups - summary$unmatchedRecords, big.mark = ","),
    format(summary$matchedRecords, big.mark = ",")))
  invisible(p)
}

#' @rdname fz_run_matching
#' @export
fz_matching_status <- function(p) {
  check_project(p)
  last <- query_value(p$con, "SELECT inputs FROM matching_run")
  if (is.na(last)) return("not_run")
  # Compared as written back, so 2 and 2.0 are the same weight.
  if (identical(to_json(from_json(last)), to_json(run_inputs(p)))) "up_to_date" else "out_of_date"
}

#' @rdname fz_run_matching
#' @export
fz_matching_summary <- function(p) {
  check_project(p)
  json <- query_value(p$con, "SELECT summary FROM matching_run")
  if (is.na(json)) NULL else from_json(json)
}

#' Matched pairs
#'
#' The last run's pairs that joined a Match group, in Record ID order, with
#' every Exact rule that held.
#'
#' @inheritParams fz_records
#' @return A data frame of `a` and `b` (Record IDs in Dataset A and B; the
#'   lower and higher when deduplicating) and `rules`, a list column.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_run_matching(p)
#' fz_matched_pairs(p, n = 5)
#' fz_close_project(p)
fz_matched_pairs <- function(p, n = Inf) {
  check_project(p)
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  pairs <- DBI::dbGetQuery(p$con, paste0("SELECT a, b, rules FROM match_pairs WHERE linked ORDER BY a, b", limit))
  pairs$rules <- I(lapply(pairs$rules, as.character))
  pairs
}

# One link of a run: `left` with `right` (or with itself when
# deduplicating), its pairs naming Datasets `pairing`.
# A Panel's links have a `key`, naming what they are made from, and are
# `kept` when the last run stored a link so named.
link_spec <- function(left, right, pairing, years = 0, suffix = "", one_to_one = FALSE, train = TRUE) {
  list(left = left, right = right, pairing = pairing, years = years, suffix = suffix, one_to_one = one_to_one,
    train = train, key = NULL, kept = FALSE)
}

# Links `link$left` with `link$right` under `plan`: the Exact rules, blocking
# and scoring, Bands, Verdicts and one-to-one linking (as the engine's
# stage_link). Leaves the kept pairs in `pair_stage` and the counts in
# `link_counts`; returns the values too common to use, per Exact rule.
stage_link <- function(p, plan, link, stage) {
  if (link$kept) return(stage_kept_link(p, plan, link, stage))
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)
  exec("CREATE OR REPLACE TEMP TABLE exact_stage (a BIGINT, b BIGINT, rule_index INTEGER, rule_name VARCHAR)")
  skipped <- list()
  for (index in seq_along(plan$rules)) {
    since <- proc.time()[["elapsed"]]
    rule <- plan$rules[[index]]
    sql <- rule_sql(rule, link$left, link$right, plan$limit)
    exec(sql$prepare)
    rows <- DBI::dbExecute(p$con, sprintf("INSERT INTO exact_stage SELECT a, b, %d, %s FROM (%s)",
      index - 1L, sql_string(rule$name), sql$pairs))
    skipped[[index]] <- list(rule = rule$name, values = query_value(p$con, "SELECT count(*) FROM exact_common"))
    stage(paste0("Exact rule: ", rule$name, link$suffix), rows, since)
    fz_message(sprintf("Exact rule '%s'%s: %s pairs.", rule$name, link$suffix, format(rows, big.mark = ",")))
  }
  pairing <- link$pairing
  exec(sprintf("CREATE OR REPLACE TEMP TABLE reviewed AS SELECT a, b FROM verdicts
    WHERE dataset_a = %s AND dataset_b = %s AND verdict IS NOT NULL", pairing[1], pairing[2]))
  if (is.null(plan$fuzzy)) {
    exec("CREATE OR REPLACE TEMP TABLE pair_stage AS
       SELECT a, b, list(rule_name ORDER BY rule_index) AS rules, NULL::DOUBLE AS score,
              []::VARCHAR[] AS levels, FALSE AS vetoed, 'match' AS band, []::VARCHAR[] AS blocks
       FROM exact_stage GROUP BY a, b",
      "INSERT INTO pair_stage
       SELECT a, b, []::VARCHAR[], NULL, []::VARCHAR[], FALSE, 'nonMatch', []::VARCHAR[]
       FROM reviewed r WHERE NOT EXISTS (SELECT 1 FROM exact_stage e WHERE e.a = r.a AND e.b = r.b)")
  } else {
    stage_fuzzy(p, plan$fuzzy, plan$blocking, plan$mapping, link$left, link$right, plan$limit, stage, link$years, link$suffix, link$train)
  }
  # A Panel link's pairs before Verdicts and one-to-one linking, for the next run to keep.
  if (!is.null(link$key)) {
    exec(sprintf("INSERT INTO run_link_pairs SELECT %s, a, b, rules, score, levels, vetoed, band, blocks FROM pair_stage",
      sql_string(link$key)))
  }
  attach_link(p, plan, link)
  count_link(p, skipped, !is.null(plan$fuzzy))
  if (!is.null(link$key)) {
    exec(sprintf("INSERT INTO run_link_counts SELECT %s, * FROM link_counts", sql_string(link$key)),
      sprintf("INSERT INTO run_links VALUES (%s)", sql_string(link$key)))
  }
  skipped
}

# Names the Datasets of each pair in `pair_stage`, attaches Verdicts, and
# links one-to-one when the link or settings say so.
attach_link <- function(p, plan, link) {
  pairing <- link$pairing
  for (sql in c(sprintf("ALTER TABLE pair_stage ADD COLUMN dataset_a BIGINT DEFAULT %s", pairing[1]),
    sprintf("ALTER TABLE pair_stage ADD COLUMN dataset_b BIGINT DEFAULT %s", pairing[2]),
    "ALTER TABLE pair_stage ADD COLUMN lost_one_to_one BOOLEAN DEFAULT FALSE",
    sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS SELECT p.*, v.verdict FROM pair_stage p %s", verdict_join(pairing)))) {
    DBI::dbExecute(p$con, sql)
  }
  if (!is.null(plan$fuzzy) && (isTRUE(plan$fuzzy$oneToOne) || link$one_to_one) && !is.null(link$right)) keep_best_matches(p)
}

# Makes a Panel link from the pairs the last run stored for it, as nothing it
# is made from has changed: Verdicts given since still apply, pairs judged
# since are scored on their own, and one-to-one linking runs again. Its
# counts are the last run's (as the engine's stage_kept_link).
stage_kept_link <- function(p, plan, link, stage) {
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)
  key <- sql_string(link$key)
  pairing <- link$pairing
  exec(sprintf("CREATE OR REPLACE TEMP TABLE reviewed AS SELECT a, b FROM verdicts
    WHERE dataset_a = %s AND dataset_b = %s AND verdict IS NOT NULL", pairing[1], pairing[2]))
  stored <- sprintf("SELECT a, b, rules, score, levels, vetoed, band, blocks FROM panel_link_pairs WHERE link = %s", key)
  reviewed <- "EXISTS (SELECT 1 FROM reviewed r WHERE r.a = s.a AND r.b = s.b)"
  settings <- plan$fuzzy
  if (is.null(settings)) {
    exec(sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS SELECT * FROM (%s) s WHERE len(rules) > 0 OR %s", stored, reviewed),
      "INSERT INTO pair_stage
       SELECT a, b, []::VARCHAR[], NULL, []::VARCHAR[], FALSE, 'nonMatch', []::VARCHAR[]
       FROM reviewed r WHERE NOT EXISTS (SELECT 1 FROM pair_stage p WHERE p.a = r.a AND p.b = r.b)")
  } else {
    exec(sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS SELECT * FROM (%s) s
        WHERE len(rules) > 0 OR score >= %d OR %s", stored, as.integer(settings$keepFrom), reviewed),
      "CREATE OR REPLACE TEMP TABLE pairs AS SELECT a, b FROM reviewed r
       WHERE NOT EXISTS (SELECT 1 FROM pair_stage p WHERE p.a = r.a AND p.b = r.b)",
      "CREATE OR REPLACE TEMP TABLE exact (a BIGINT, b BIGINT, rules VARCHAR[])")
    scored <- lapply(scored_fields(settings, plan$mapping), function(s) {
      s$years_between <- link$years
      s
    })
    scorer <- if (identical(settings$scoring, "probabilistic")) probabilistic_scorer(p, plan$mapping, scored)
    exec(sprintf("INSERT INTO pair_stage SELECT *, %s, []::VARCHAR[] FROM (%s)",
      band_sql(settings$upperThreshold, settings$lowerThreshold),
      scored_pairs_sql(settings, scored, link$left, link$right %||% link$left, scorer)))
  }
  exec(sprintf("CREATE OR REPLACE TEMP TABLE link_counts AS SELECT kind, key, n FROM panel_link_counts WHERE link = %s", key),
    sprintf("INSERT INTO run_link_pairs SELECT * FROM panel_link_pairs WHERE link = %s", key),
    sprintf("INSERT INTO run_link_counts SELECT * FROM panel_link_counts WHERE link = %s", key),
    sprintf("INSERT INTO run_links VALUES (%s)", key))
  rows <- query_value(p$con, "SELECT count(*) FROM pair_stage")
  stage(NULL, NULL, NULL, list(name = paste0("Kept", link$suffix), rows = rows, ms = 0, reused = TRUE))
  fz_message(sprintf("Kept the last run's links%s.", link$suffix))
  attach_link(p, plan, link)
  lapply(seq_along(plan$rules), function(index) list(rule = plan$rules[[index]]$name,
    values = query_value(p$con, "SELECT coalesce(sum(n), 0)::UBIGINT FROM link_counts WHERE kind = 'skipped' AND key = ?",
      list(index - 1L))))
}

# What a Panel's links are made under besides their Records: the run's
# inputs without the Waves (keys sorted, as serde_json's Value writes them),
# and the Model's inputs.
link_settings <- function(p, plan) {
  inputs <- run_inputs(p)
  inputs$cleaning$datasets <- NULL
  model <- if (!is.null(plan$fuzzy) && identical(plan$fuzzy$scoring, "probabilistic")) {
    query_value(p$con, "SELECT inputs FROM trained_model")
  } else NA
  # The Model's inputs as Rust's Debug writes an Option<String>.
  model <- if (is.na(model)) "None" else sprintf("Some(\"%s\")", gsub("\"", "\\\"", gsub("\\", "\\\\", model, fixed = TRUE), fixed = TRUE))
  paste0(to_json(sort_keys(inputs)), "\n", model)
}

# `x` with every object's keys in byte order.
sort_keys <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
  for (i in seq_along(x)) if (is.list(x[[i]])) x[[i]] <- sort_keys(x[[i]])
  x
}

# A fingerprint of every Record `table` holds, values and all.
table_contents <- function(p, table) {
  got <- DBI::dbGetQuery(p$con, sprintf("SELECT count(*)::VARCHAR AS n, sum(hash(t))::VARCHAR AS h FROM %s t", table))
  paste0(got$n, ":", if (is.na(got$h)) "" else got$h)
}

# `link` named by what it is made from (`settings`, and `left` and `right`,
# its sides' contents), and kept when the last run stored a link so named.
key_link <- function(p, link, settings, left, right) {
  text <- sprintf("%s\n%s %s %s\n%s\n%s", settings, format(link$pairing[1], scientific = FALSE),
    format(link$pairing[2], scientific = FALSE), rust_num(link$years), left, right)
  link$key <- query_value(p$con, "SELECT 'cp_link_' || substr(sha256(?), 1, 16)", list(text))
  link$kept <- query_value(p$con, "SELECT count(*) > 0 FROM panel_links WHERE link = ?", list(link$key))
  link
}

# Links a Panel's `waves`, in date order: each Wave with the one before it,
# then the gap pass, which tries the Wave's Records still without a Match or
# Review pair against those of each earlier Wave, nearest first (as the
# engine's stage_panel). Leaves every link's pairs in `pair_stage` and their
# summed counts in `run_counts`.
stage_panel <- function(p, plan, waves, stage) {
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)
  exec("CREATE OR REPLACE TEMP TABLE panel_counts (kind VARCHAR, key BIGINT, n UBIGINT)")
  # One Model scores every link: it learns from each Wave with the one before.
  if (!is.null(plan$fuzzy) && identical(plan$fuzzy$scoring, "probabilistic")) {
    trained <- stage_panel_training(p, plan$fuzzy, plan$blocking, plan$mapping, plan$limit, stage, across_waves = TRUE)
    stage(trained$name, trained$rows, NULL, trained)
    exec("DROP TABLE IF EXISTS training_candidates")
  }
  exec("CREATE OR REPLACE TEMP TABLE run_links (link VARCHAR)",
    "CREATE OR REPLACE TEMP TABLE run_link_pairs AS SELECT * FROM panel_link_pairs LIMIT 0",
    "CREATE OR REPLACE TEMP TABLE run_link_counts AS SELECT * FROM panel_link_counts LIMIT 0")
  # A link keeps the last run's pairs while nothing it is made from changes:
  # the settings, the Model, and the Records on each side.
  settings <- link_settings(p, plan)
  contents <- lapply(waves, function(w) table_contents(p, clean_table(w$dataset)))
  skipped <- list()
  links <- list()
  gather <- function(one, link, first) {
    force(one) # staging the link makes `pair_stage`
    exec(if (first) "CREATE OR REPLACE TEMP TABLE panel_pairs AS SELECT * FROM pair_stage"
         else "INSERT INTO panel_pairs SELECT * FROM pair_stage",
      "INSERT INTO panel_counts SELECT * FROM link_counts")
    for (s in one) {
      i <- match(s$rule, vapply(skipped, `[[`, "", "rule"))
      if (is.na(i)) skipped[[length(skipped) + 1]] <<- s else skipped[[i]]$values <<- skipped[[i]]$values + s$values
    }
    links[[length(links) + 1]] <<- list(datasetA = link$pairing[1], datasetB = link$pairing[2], kept = link$kept)
  }
  # Records with a Match or Review pair are spoken for: a Wave's on its
  # later side, an earlier Wave's on its earlier.
  taken <- function(end, column, dataset) {
    sprintf("SELECT %s FROM panel_pairs WHERE %s = %s AND (%s OR band = 'review')", end, column, dataset, LINKED_SQL)
  }
  for (k in seq(2, length(waves))) {
    before <- waves[[k - 1]]
    now <- waves[[k]]
    link <- link_spec(clean_table(before$dataset), clean_table(now$dataset), c(before$dataset, now$dataset),
      years_between(before, now), sprintf(" (Waves %d\u2013%d)", k - 1L, k), one_to_one = TRUE, train = FALSE)
    link <- key_link(p, link, settings, contents[[k - 1]], contents[[k]])
    gather(stage_link(p, plan, link, stage), link, k == 2)
    for (j in rev(seq_len(k - 2))) {
      earlier <- waves[[j]]
      exec(sprintf("CREATE OR REPLACE TEMP TABLE gap_left AS SELECT * FROM %s WHERE record_id NOT IN (%s)",
          clean_table(earlier$dataset), taken("a", "dataset_a", earlier$dataset)),
        sprintf("CREATE OR REPLACE TEMP TABLE gap_right AS SELECT * FROM %s WHERE record_id NOT IN (%s)",
          clean_table(now$dataset), taken("b", "dataset_b", now$dataset)))
      if (query_value(p$con, "SELECT count(*) FROM gap_left") == 0 ||
          query_value(p$con, "SELECT count(*) FROM gap_right") == 0) next
      link <- link_spec("gap_left", "gap_right", c(earlier$dataset, now$dataset), years_between(earlier, now),
        sprintf(" (Waves %d\u2013%d, missed between)", j, k), one_to_one = TRUE, train = FALSE)
      link <- key_link(p, link, settings, table_contents(p, "gap_left"), table_contents(p, "gap_right"))
      gather(stage_link(p, plan, link, stage), link, FALSE)
    }
  }
  exec("CREATE OR REPLACE TEMP TABLE pair_stage AS SELECT * FROM panel_pairs",
    "CREATE OR REPLACE TEMP TABLE run_counts AS
       SELECT kind, key, sum(n)::UBIGINT AS n FROM panel_counts GROUP BY kind, key",
    "DROP TABLE panel_pairs", "DROP TABLE panel_counts",
    "DROP TABLE IF EXISTS gap_left", "DROP TABLE IF EXISTS gap_right")
  list(skipped = skipped, links = links)
}

# SQL true for a row of `decisions` or `verdicts` on `datasets`: for a
# Panel, between any two of its Waves.
run_decided_on <- function(datasets) {
  if (identical(datasets$mode, "panel")) {
    ids <- paste(dataset_ids(datasets), collapse = ", ")
    return(sprintf("dataset_a IN (%s) AND dataset_b IN (%s)", ids, ids))
  }
  ids <- mapping_ids(datasets)
  pairing <- if (length(ids) > 1) ids else c(ids, ids)
  sprintf("dataset_a = %s AND dataset_b = %s", pairing[1], pairing[2])
}

# SQL for the position, from 0, of the Wave whose Dataset is in `column`.
wave_position_sql <- function(datasets, column) {
  sprintf("(CASE %s%s END)", column,
    paste(sprintf(" WHEN %s THEN %d", dataset_ids(datasets), seq_along(datasets$waves) - 1L), collapse = ""))
}

# Everything a run's result depends on, as the app keeps it to tell when the
# result is out of date.
run_inputs <- function(p) {
  list(
    cleaning = applied_mapping(p),
    rules = stored_rules(p),
    settings = fz_match_settings(p),
    fuzzy = fz_fuzzy_settings(p)
  )
}

# Fuzzy settings that can find and score Candidate pairs, or NULL.
runnable_fuzzy <- function(p, mapping) {
  settings <- fz_fuzzy_settings(p)
  if (is.null(settings)) return(NULL)
  if (length(enabled_blocking(settings)) == 0 || length(scored_fields(settings, mapping)) == 0) return(NULL)
  settings
}

# The switched-on Blocking rules that have keys.
enabled_blocking <- function(settings) {
  Filter(function(r) isTRUE(r$enabled) && length(r$keys) > 0, settings$blockingRules)
}

# SQL joining each pair in alias `p` to its Verdict, as alias `v`.
verdict_join <- function(pairing) {
  sprintf("LEFT JOIN verdicts v ON v.dataset_a = %s AND v.dataset_b = %s AND v.a = p.a AND v.b = p.b",
    pairing[1], pairing[2])
}

# What the link found, counted in temp table `link_counts` (kind, key, n).
count_link <- function(p, skipped, fuzzy) {
  sql <- "CREATE OR REPLACE TEMP TABLE link_counts AS
    SELECT 'exact' AS kind, rule_index::BIGINT AS key, count(*)::UBIGINT AS n
    FROM exact_stage GROUP BY rule_index"
  if (fuzzy) {
    sql <- paste(sql, "UNION ALL SELECT 'block', rule_index, count(*) FROM candidate_stage GROUP BY rule_index
      UNION ALL SELECT 'nonMatch', 0, count(*) FROM scored_stage WHERE band = 'nonMatch'
      UNION ALL SELECT 'vetoed', 0, count(*) FROM scored_stage WHERE vetoed
      UNION ALL SELECT 'bin', bin, pairs FROM histogram_stage")
  }
  for (index in seq_along(skipped)) {
    sql <- paste(sql, sprintf("UNION ALL SELECT 'skipped', %d, %s", index - 1L, format(skipped[[index]]$values, scientific = FALSE)))
  }
  DBI::dbExecute(p$con, sql)
}

# Builds groups from the Matches in `pair_stage` into temp table
# `group_stage (side, record_id, group_id)`, by giving every Record the
# smallest label it is joined to.
stage_groups <- function(p, datasets) {
  if (identical(datasets$mode, "panel")) {
    # A Record's node is its Record ID offset by its Wave's position.
    node <- function(record, dataset) sprintf("%s + %s * %s", record, wave_position_sql(datasets, dataset), SIDE_B_OFFSET)
    x <- node("a", "dataset_a")
    y <- node("b", "dataset_b")
    ids <- dataset_ids(datasets)
    nodes <- paste(sprintf("SELECT record_id + %d * %s AS node FROM %s", seq_along(ids) - 1L, SIDE_B_OFFSET,
      clean_table(ids)), collapse = " UNION ALL ")
    side <- sprintf("(node // %s)::TINYINT", SIDE_B_OFFSET)
  } else {
    ids <- mapping_ids(datasets)
    b_offset <- if (length(ids) == 1) "0" else SIDE_B_OFFSET
    nodes <- if (length(ids) == 1) sprintf("SELECT record_id AS node FROM %s", clean_table(ids)) else
      sprintf("SELECT record_id AS node FROM %s UNION ALL SELECT record_id + %s FROM %s",
        clean_table(ids[1]), SIDE_B_OFFSET, clean_table(ids[2]))
    x <- "a"
    y <- sprintf("b + %s", b_offset)
    side <- sprintf("CASE WHEN node >= %s THEN 1 ELSE 0 END", SIDE_B_OFFSET)
  }
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE group_edges AS
      SELECT DISTINCT %s AS x, %s AS y FROM pair_stage WHERE %s
      UNION SELECT DISTINCT %s, %s FROM pair_stage WHERE %s", x, y, LINKED_SQL, y, x, LINKED_SQL))
  # Only Records with a linked pair can change label, so only they are relabelled.
  DBI::dbExecute(p$con, "CREATE OR REPLACE TEMP TABLE group_labels AS
      SELECT x AS node, x AS label FROM (SELECT DISTINCT x FROM group_edges)")
  repeat {
    DBI::dbExecute(p$con, "CREATE OR REPLACE TEMP TABLE group_next AS
        SELECT l.node, least(l.label, coalesce(min(n.label), l.label)) AS label
        FROM group_labels l
        LEFT JOIN group_edges e ON e.x = l.node
        LEFT JOIN group_labels n ON n.node = e.y
        GROUP BY l.node, l.label")
    changed <- query_value(p$con, "SELECT count(*) FROM group_next n JOIN group_labels l USING (node) WHERE n.label <> l.label")
    DBI::dbExecute(p$con, "DROP TABLE group_labels")
    DBI::dbExecute(p$con, "ALTER TABLE group_next RENAME TO group_labels")
    if (changed == 0) break
  }
  DBI::dbExecute(p$con, sprintf("CREATE OR REPLACE TEMP TABLE group_stage AS
      SELECT %s AS side,
             node %% %s AS record_id,
             dense_rank() OVER (ORDER BY label) AS group_id
      FROM (
          SELECT node, label FROM group_labels
          UNION ALL
          SELECT n.node, n.node FROM (%s) n ANTI JOIN group_labels l ON l.node = n.node
      )", side, SIDE_B_OFFSET, nodes))
  DBI::dbExecute(p$con, "DROP TABLE group_labels")
  DBI::dbExecute(p$con, "DROP TABLE group_edges")
}

# SQL replacing the summary of the Match groups of two or more Records.
group_summary_sql <- function(datasets) {
  # A pair's first Record: in a Panel, the Record of the pair's first Wave.
  side <- if (identical(datasets$mode, "panel")) wave_position_sql(datasets, "p.dataset_a") else "0"
  member <- sprintf("g.side = %s AND g.record_id = p.a", side)
  c("DELETE FROM group_summary", sprintf("INSERT INTO group_summary
     WITH sizes AS (
         SELECT group_id, count(*) AS size,
                count(*) FILTER (WHERE side = 0) AS a_records,
                count(*) FILTER (WHERE side = 1) AS b_records
         FROM group_members GROUP BY group_id HAVING count(*) > 1
     ),
     linked AS (SELECT * FROM match_pairs WHERE linked),
     group_rules AS (
         SELECT group_id, list(DISTINCT rule_name ORDER BY rule_name) AS rules
         FROM (SELECT g.group_id, unnest(p.rules) AS rule_name
               FROM linked p JOIN group_members g ON %s)
         GROUP BY group_id
     ),
     group_scores AS (
         SELECT g.group_id, min(p.score) AS lowest_score
         FROM linked p JOIN group_members g ON %s
         GROUP BY g.group_id
     )
     SELECT s.group_id, s.size, s.a_records, s.b_records, coalesce(r.rules, []::VARCHAR[]), sc.lowest_score
     FROM sizes s LEFT JOIN group_rules r USING (group_id)
     LEFT JOIN group_scores sc USING (group_id)", member, member))
}

# Groups holding both Records of a pair judged Unmatched, from `members`.
conflicts_sql <- function(datasets, members) {
  # A Panel's members are by Wave position, and its Verdicts by Wave.
  if (identical(datasets$mode, "panel")) {
    return(sprintf("SELECT DISTINCT ga.group_id FROM verdicts v
       JOIN %s ga ON ga.side = %s AND ga.record_id = v.a
       JOIN %s gb ON gb.side = %s AND gb.record_id = v.b
       WHERE %s AND v.verdict = 'unmatched' AND ga.group_id = gb.group_id",
      members, wave_position_sql(datasets, "v.dataset_a"), members, wave_position_sql(datasets, "v.dataset_b"),
      run_decided_on(datasets)))
  }
  ids <- mapping_ids(datasets)
  pairing <- if (length(ids) > 1) ids else c(ids, ids)
  sprintf("SELECT DISTINCT ga.group_id FROM verdicts v
     JOIN %s ga ON ga.side = 0 AND ga.record_id = v.a
     JOIN %s gb ON gb.side = %d AND gb.record_id = v.b
     WHERE v.dataset_a = %s AND v.dataset_b = %s AND v.verdict = 'unmatched'
       AND ga.group_id = gb.group_id", members, members, length(ids) - 1L, pairing[1], pairing[2])
}

# The run's key figures, in the app's MatchSummary shape.
staged_summary <- function(p, rules, skipped, datasets) {
  pairs_per_rule <- lapply(seq_along(rules), function(index) list(rule = rules[[index]]$name,
    pairs = query_value(p$con, "SELECT coalesce(sum(n), 0)::UBIGINT FROM run_counts WHERE kind = 'exact' AND key = ?",
      list(index - 1L))))
  summary <- list(
    records = list(),
    matchedRecords = 0,
    unmatchedRecords = 0,
    groups = 0,
    largestGroup = 0,
    flaggedGroups = 0,
    pairsPerRule = pairs_per_rule,
    skipped = skipped,
    runTimeMs = 0,
    blocking = list(),
    bands = list(matched = 0, review = 0, nonMatch = 0),
    vetoed = 0,
    conflictingGroups = 0,
    # shortcut: no Heavy spill / Many pairs warnings; R does not measure spill per Stage.
    warnings = list()
  )
  figures <- group_figures(p, datasets)
  summary[names(figures)] <- figures
  summary
}

# The summary's figures about the Match groups in `group_stage` (as the
# engine's set_group_figures).
group_figures <- function(p, datasets) {
  sides <- DBI::dbGetQuery(p$con, "SELECT side, count(*) AS n FROM group_stage GROUP BY side ORDER BY side")
  large <- fz_match_settings(p)$largeGroupSize
  figures <- DBI::dbGetQuery(p$con, sprintf("SELECT count(*) AS groups, coalesce(max(n), 0) AS largest,
      coalesce(sum(n) FILTER (WHERE n > 1), 0) AS matched, coalesce(sum(n) FILTER (WHERE n = 1), 0) AS unmatched,
      count(*) FILTER (WHERE n > %s) AS flagged
    FROM (SELECT count(*) AS n FROM group_stage GROUP BY group_id)", format(large, scientific = FALSE)))
  list(
    records = lapply(seq_len(nrow(sides)), function(i) list(side = if (sides$side[i] == 1) "b" else "a", records = sides$n[i])),
    matchedRecords = figures$matched,
    unmatchedRecords = figures$unmatched,
    groups = figures$groups,
    largestGroup = figures$largest,
    flaggedGroups = figures$flagged,
    conflictingGroups = query_value(p$con, sprintf("SELECT count(*) FROM (%s)", conflicts_sql(datasets, "group_stage")))
  )
}

drop_temp_tables <- function(p, tables) {
  if (!isTRUE(p$open)) return()
  for (table in tables) try(DBI::dbExecute(p$con, sprintf("DROP TABLE IF EXISTS temp.main.%s", table)), silent = TRUE)
}

# Finds every Blocking rule's Candidate pairs into temp table `candidate_stage`.
stage_candidates <- function(p, blocking, mapping, left, right, limit, stage, suffix = "") {
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)
  projected <- projected_fields(mapping)
  exec("CREATE OR REPLACE TEMP TABLE candidate_stage (a BIGINT, b BIGINT, rule_index INTEGER)")
  prepare_double_metaphone(p, blocking, c(left, right))
  for (index in seq_along(blocking)) {
    since <- proc.time()[["elapsed"]]
    rule <- blocking[[index]]
    sql <- candidate_sql(rule, left, right, limit, projected)
    exec(sql$prepare)
    rows <- DBI::dbExecute(p$con, sprintf("INSERT INTO candidate_stage SELECT a, b, %d FROM (%s)", index - 1L, sql$pairs))
    stage(paste0("Blocking: ", rule$name, suffix), rows, since)
    fz_message(sprintf("Blocking rule '%s'%s: %s Candidate pairs.", rule$name, suffix, format(rows, big.mark = ",")))
  }
}

# Finds Candidate pairs, scores every pair a rule or blocking found, and
# leaves the kept ones in `pair_stage` with their Band and Blocking rules.
stage_fuzzy <- function(p, settings, blocking, mapping, left, right, limit, stage, years = 0, suffix = "", train = TRUE) {
  exec <- function(...) for (sql in c(...)) DBI::dbExecute(p$con, sql)
  stage_candidates(p, blocking, mapping, left, right, limit, stage, suffix)
  # Ages are compared allowing for the time between the two sides.
  scored <- lapply(scored_fields(settings, mapping), function(s) {
    s$years_between <- years
    s
  })
  scorer <- NULL
  if (identical(settings$scoring, "probabilistic")) {
    if (train) {
      trained <- stage_training(p, blocking, list(training_part(left, right, "SELECT DISTINCT a, b FROM candidate_stage", scored)))
      stage(trained$name, trained$rows, NULL, trained)
    }
    scorer <- probabilistic_scorer(p, mapping, scored)
  }
  since <- proc.time()[["elapsed"]]
  scored_sql <- scored_pairs_sql(settings, scored, left, right %||% left, scorer)
  band <- band_sql(settings$upperThreshold, settings$lowerThreshold)
  exec("CREATE OR REPLACE TEMP TABLE exact AS
      SELECT a, b, list(rule_name ORDER BY rule_index) AS rules FROM exact_stage GROUP BY a, b",
    "CREATE OR REPLACE TEMP TABLE pairs AS SELECT a, b FROM exact_stage UNION SELECT a, b FROM candidate_stage",
    paste("CREATE OR REPLACE TEMP TABLE score_cp AS", scored_sql))
  stage(paste0("Scoring", suffix), query_value(p$con, "SELECT count(*) FROM score_cp"), since)
  # Reviewed pairs neither a rule nor blocking found are scored on their own,
  # and stay out of the counts.
  exec("CREATE OR REPLACE TEMP TABLE unfound AS
      SELECT a, b FROM reviewed r WHERE NOT EXISTS (SELECT 1 FROM score_cp s WHERE s.a = r.a AND s.b = r.b)",
    "CREATE OR REPLACE TEMP TABLE pairs AS SELECT a, b FROM unfound",
    sprintf("CREATE OR REPLACE TEMP TABLE scored_stage AS
      SELECT *, %s AS band FROM (SELECT * FROM score_cp UNION ALL (%s))", band, scored_sql),
    "CREATE OR REPLACE TEMP TABLE histogram_stage AS
      SELECT least(floor(score), 100)::INTEGER AS bin, count(*)::UBIGINT AS pairs
      FROM scored_stage ANTI JOIN unfound USING (a, b)
      WHERE NOT vetoed AND score IS NOT NULL GROUP BY bin
      UNION ALL
      SELECT -1, count(*)::UBIGINT FROM scored_stage ANTI JOIN unfound USING (a, b) WHERE vetoed",
    sprintf("CREATE OR REPLACE TEMP TABLE pair_stage AS
      SELECT s.*, []::VARCHAR[] AS blocks FROM scored_stage s
      WHERE len(rules) > 0 OR score >= %d
         OR EXISTS (SELECT 1 FROM reviewed r WHERE r.a = s.a AND r.b = s.b)", as.integer(settings$keepFrom)))
  # Each kept pair's Blocking rules, in the settings' order.
  names <- paste(sprintf("CASE WHEN rules & %s <> 0 THEN %s END",
    format(2^(seq_along(blocking) - 1), scientific = FALSE), sql_string(vapply(blocking, `[[`, "", "name"))), collapse = ", ")
  exec(sprintf("CREATE OR REPLACE TEMP TABLE pair_blocks AS
      SELECT a, b, list_filter([%s]::VARCHAR[], lambda name: name IS NOT NULL) AS blocks
      FROM (SELECT c.a, c.b, bit_or(1::UBIGINT << c.rule_index) AS rules
            FROM candidate_stage c JOIN (SELECT a, b FROM pair_stage) p USING (a, b)
            GROUP BY c.a, c.b)", names),
    "CREATE OR REPLACE TEMP TABLE pair_stage AS
      SELECT p.* EXCLUDE (blocks), coalesce(k.blocks, []::VARCHAR[]) AS blocks
      FROM pair_stage p LEFT JOIN pair_blocks k USING (a, b)",
    "DROP TABLE pair_blocks")
}

# One-to-one linking over `pair_stage`: pairs with a Matched Verdict are kept
# first; then, in rounds, each Match pair that is the best for both of its
# Records (Exact rule matches first, then by Score, ties to the lower Record
# IDs). Match pairs not kept become Review.
keep_best_matches <- function(p) {
  DBI::dbExecute(p$con, "UPDATE pair_stage SET lost_one_to_one = FALSE")
  DBI::dbExecute(p$con, "CREATE OR REPLACE TEMP TABLE kept_pairs AS SELECT a, b FROM pair_stage WHERE verdict = 'matched'")
  repeat {
    kept <- DBI::dbExecute(p$con, "INSERT INTO kept_pairs
      WITH open AS (
          SELECT a, b, (len(rules) > 0)::INTEGER AS by_rule, coalesce(score, 0) AS score
          FROM pair_stage
          WHERE band = 'match' AND coalesce(verdict, 'uncertain') = 'uncertain'
            AND a NOT IN (SELECT a FROM kept_pairs)
            AND b NOT IN (SELECT b FROM kept_pairs)
      ),
      ranked AS (
          SELECT a, b,
                 row_number() OVER (PARTITION BY a ORDER BY by_rule DESC, score DESC, b) AS for_a,
                 row_number() OVER (PARTITION BY b ORDER BY by_rule DESC, score DESC, a) AS for_b
          FROM open
      )
      SELECT a, b FROM ranked WHERE for_a = 1 AND for_b = 1")
    if (kept == 0) break
  }
  # A pair judged Unmatched was never in the running, so lost nothing.
  DBI::dbExecute(p$con, "UPDATE pair_stage SET band = 'review', lost_one_to_one = TRUE
    WHERE band = 'match' AND coalesce(verdict, '') <> 'unmatched'
      AND NOT EXISTS (SELECT 1 FROM kept_pairs k WHERE k.a = pair_stage.a AND k.b = pair_stage.b)")
  DBI::dbExecute(p$con, "DROP TABLE kept_pairs")
}

# Adds what blocking and scoring found to `summary`.
add_fuzzy_summary <- function(p, summary, blocking) {
  summary$blocking <- lapply(seq_along(blocking), function(index) list(rule = blocking[[index]]$name,
    pairs = query_value(p$con, "SELECT coalesce(sum(n), 0)::UBIGINT FROM run_counts WHERE kind = 'block' AND key = ?", list(index - 1L))))
  counts <- DBI::dbGetQuery(p$con, "SELECT (SELECT count(*) FROM pair_stage WHERE band = 'match') AS matched,
      (SELECT count(*) FROM pair_stage WHERE band = 'review') AS review,
      (SELECT coalesce(sum(n), 0)::UBIGINT FROM run_counts WHERE kind = 'nonMatch') AS non_match,
      (SELECT coalesce(sum(n), 0)::UBIGINT FROM run_counts WHERE kind = 'vetoed') AS vetoed")
  summary$bands <- list(matched = counts$matched, review = counts$review, nonMatch = counts$non_match)
  summary$vetoed <- counts$vetoed
  summary
}
