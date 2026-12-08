# Probabilistic (Fellegi-Sunter) scoring (as the engine's probabilistic.rs):
# Training a Model of how often true matches (m) and random pairs (u) show
# each Comparison level, and of the Prior share of pairs that are matches. u
# comes from a seeded random sample of all pairs, m and the Prior from EM on
# the Candidate pairs.

# The levels a Model has probabilities for. Missing has none.
MODEL_LEVELS <- c("exact", "close", "partial", "disagree")
U_SAMPLE <- 1e6
U_SEED <- 7919
EM_ROUNDS <- 1000
EM_TOLERANCE <- 1e-9
# The smallest probability kept, so no level's Match weight is infinite.
PROBABILITY_FLOOR <- 1e-6

#' Train the probabilistic scoring Model
#'
#' Probabilistic scoring weighs each Field's Comparison level by how often
#' true matches show it (m) against how often random pairs do (u).
#' `fz_train_model()` estimates those from the Candidate pairs of the saved
#' fuzzy settings and a seeded random sample of all pairs, and saves the
#' Model. A Model trained from the same Cleaning, Blocking rules and
#' comparisons is kept as it is. [fz_run_matching()] trains it when needed.
#' `fz_model()` returns the saved Model.
#'
#' @inheritParams fz_close_project
#' @return `fz_train_model()` and `fz_model()`: the Model as a list in the
#'   app's shape (`prior`, and per Field the `m` and `u` of each level), or
#'   `NULL` from `fz_model()` before any Training.
#' @export
fz_train_model <- function(p) {
  check_project(p)
  switch(fz_cleaning_status(p),
    not_applied = fz_abort("CLEANING_NOT_APPLIED", "Apply Cleaning with fz_apply_cleaning() first."),
    out_of_date = fz_abort("CLEANING_OUT_OF_DATE", "The Mapping changed since Cleaning was applied; run fz_apply_cleaning() again.")
  )
  mapping <- applied_mapping(p)
  settings <- fz_fuzzy_settings(p)
  if (is.null(settings)) fz_abort("NO_FUZZY_SETTINGS", "Save fuzzy settings with fz_save_fuzzy_settings() first.")
  blocking <- enabled_blocking(settings)
  scored <- scored_fields(settings, mapping)
  if (length(blocking) == 0 || length(scored) == 0) nothing_to_train()
  ids <- mapping_ids(mapping$datasets)
  left <- clean_table(ids[1])
  right <- if (length(ids) > 1) clean_table(ids[2])
  on.exit(drop_temp_tables(p, RUN_TEMP_TABLES), add = TRUE)
  stage_candidates(p, blocking, mapping, left, right, fz_match_settings(p)$commonValueLimit, function(...) NULL)
  stage_training(p, blocking, scored, left, right)
  fz_model(p)
}

#' @rdname fz_train_model
#' @export
fz_model <- function(p) {
  check_project(p)
  json <- query_value(p$con, "SELECT model FROM trained_model")
  if (is.na(json)) NULL else from_json(json)
}

nothing_to_train <- function() {
  fz_abort("NOTHING_TO_TRAIN", "Switch on a Blocking rule and a compared Field, with records to pair, first.")
}

# What a Model is trained from, as the engine saves it beside the Model: when
# any of it changes, the Model is out of date.
training_inputs <- function(p, blocking, scored) {
  comparisons <- vapply(scored, function(s) {
    cutoffs <- s$scoring$cutoffs
    sprintf("[%s,%s,{\"close\":%s,\"partial\":%s}]", to_json(s$scoring$field), to_json(s$scoring$comparator),
      serde_f64(cutoffs$close), serde_f64(cutoffs$partial))
  }, "")
  sprintf("{\"cleaning\":%s,\"blocking\":%s,\"comparisons\":[%s],\"common_value_limit\":%s}",
    query_value(p$con, "SELECT mapping FROM cleaning_applied"), to_json(blocking),
    paste(comparisons, collapse = ","), format(fz_match_settings(p)$commonValueLimit, scientific = FALSE))
}

# Trains and saves a Model from the Candidate pairs in `candidate_stage`,
# unless the saved one was trained from the same inputs. Returns the stage.
stage_training <- function(p, blocking, scored, left, right) {
  since <- proc.time()[["elapsed"]]
  inputs <- training_inputs(p, blocking, scored)
  candidates <- query_value(p$con, "SELECT count(*) FROM (SELECT DISTINCT a, b FROM candidate_stage)")
  if (identical(query_value(p$con, "SELECT inputs FROM trained_model"), inputs)) {
    return(list(name = "Training", rows = candidates, ms = 0, reused = TRUE))
  }
  fz_message("Training the probabilistic Model.")
  json <- model_json(estimate_model(p, scored, left, right))
  in_transaction(p, {
    DBI::dbExecute(p$con, "DELETE FROM trained_model")
    DBI::dbExecute(p$con, "INSERT INTO trained_model (inputs, model) VALUES (?, ?)", params = list(inputs, json))
  })
  list(name = "Training", rows = candidates, ms = round((proc.time()[["elapsed"]] - since) * 1000))
}

# Estimates a Model from the Candidate pairs and a random sample of all pairs.
estimate_model <- function(p, scored, left, right) {
  records <- function(table) query_value(p$con, sprintf("SELECT count(*) FROM %s", table))
  n_left <- records(left)
  n_right <- if (is.null(right)) n_left else records(right)
  all_pairs <- if (is.null(right)) n_left * (n_left - 1) / 2 else n_left * n_right
  candidates <- level_patterns(p, scored, "SELECT DISTINCT a, b FROM candidate_stage", left, right)
  candidate_count <- sum(candidates$n)
  if (candidate_count == 0) nothing_to_train()
  sample <- format(min(U_SAMPLE, floor(all_pairs)), scientific = FALSE)
  random_pair <- function(side, count) sprintf("(hash(i * 2 + %d + %d) %% %s)::BIGINT + 1", side, U_SEED, format(count, scientific = FALSE))
  ra <- random_pair(0, n_left)
  rb <- random_pair(1, n_right)
  random <- sprintf("SELECT %s AS a, %s AS b FROM range(0, %s) r(i)", ra, rb, sample)
  if (is.null(right)) random <- sprintf("SELECT least(a, b) AS a, greatest(a, b) AS b FROM (%s) WHERE a <> b", random)
  u <- level_probabilities(level_patterns(p, scored, random, left, right), 1)
  em <- expectation_maximisation(candidates, u)
  list(
    prior = min(max(em$prior * candidate_count / all_pairs, PROBABILITY_FLOOR), 1),
    fields = lapply(seq_along(scored), function(k) list(field = scored[[k]]$scoring$field,
      levels = lapply(seq_along(MODEL_LEVELS), function(l) list(level = MODEL_LEVELS[l], m = em$m[k, l], u = u[k, l]))))
  )
}

# How many of the pairs `pairs` (a SELECT of a, b) show each pattern of
# levels: `levels`, a matrix of each Field's level as an index into
# MODEL_LEVELS (NA when missing), and `n`, the pairs showing each.
level_patterns <- function(p, scored, pairs, left, right) {
  levels <- vapply(scored, function(f) comparison_sql(f, "x", "y")$level, "")
  rows <- DBI::dbGetQuery(p$con, sprintf("SELECT [%s]::VARCHAR[] AS levels, count(*)::DOUBLE AS n
      FROM (%s) p
      JOIN %s x ON x.record_id = p.a
      JOIN %s y ON y.record_id = p.b
      GROUP BY ALL", paste(levels, collapse = ", "), pairs, sounds_sql(scored, left), sounds_sql(scored, right %||% left)))
  index <- matrix(match(unlist(rows$levels), MODEL_LEVELS), ncol = length(scored), byrow = TRUE)
  list(levels = index, n = rows$n)
}

# Each Field's share of filled pairs at each level (a Field by level matrix),
# counting each pattern `weight` times its pairs.
level_probabilities <- function(patterns, weight) {
  w <- patterns$n * weight
  t(apply(patterns$levels, 2, function(level) {
    counts <- vapply(seq_along(MODEL_LEVELS), function(l) sum(w[which(level == l)]), 0)
    total <- sum(counts)
    if (total > 0) pmax(counts / total, PROBABILITY_FLOOR) else rep(0.25, length(MODEL_LEVELS))
  }))
}

# EM over Candidate pairs `patterns`, as a mix of matches and non-matches,
# starting u from `u_random`. Returns m and the candidates' match share.
expectation_maximisation <- function(patterns, u_random) {
  fields <- nrow(u_random)
  m <- matrix(c(0.7, 0.1, 0.1, 0.1), fields, length(MODEL_LEVELS), byrow = TRUE)
  u <- u_random
  prior <- 0.1
  total <- sum(patterns$n)
  for (round in seq_len(EM_ROUNDS)) {
    pm <- rep(prior, length(patterns$n))
    pu <- rep(1 - prior, length(patterns$n))
    for (k in seq_len(fields)) {
      level <- patterns$levels[, k]
      filled <- !is.na(level)
      pm[filled] <- pm[filled] * m[k, level[filled]]
      pu[filled] <- pu[filled] * u[k, level[filled]]
    }
    matched <- pm / (pm + pu)
    new_prior <- sum(patterns$n * matched) / total
    new_m <- level_probabilities(patterns, matched)
    new_u <- level_probabilities(patterns, 1 - matched)
    change <- max(abs(prior - new_prior), abs(m - new_m), abs(u - new_u))
    m <- new_m
    u <- new_u
    prior <- new_prior
    if (change < EM_TOLERANCE) break
  }
  list(m = m, prior = prior)
}

# A Model as serde_json writes it.
model_json <- function(model) {
  fields <- vapply(model$fields, function(f) {
    levels <- vapply(f$levels, function(l) sprintf("{\"level\":\"%s\",\"m\":%s,\"u\":%s}", l$level, serde_f64(l$m), serde_f64(l$u)), "")
    sprintf("{\"field\":%s,\"levels\":[%s]}", to_json(f$field), paste(levels, collapse = ","))
  }, "")
  sprintf("{\"prior\":%s,\"fields\":[%s]}", serde_f64(model$prior), paste(fields, collapse = ","))
}

# A double as serde_json (ryu) writes it: the shortest text that reads back
# the same, `1.0` for a whole number, and an exponent outside 1e-5 to 1e16.
serde_f64 <- function(x) {
  if (x == 0) return("0.0")
  # Read back with jsonlite's C parser: R's as.numeric() can be off by one bit at 16-17 digits.
  for (digits in 1:17) if (jsonlite::parse_json(sprintf("%.*e", digits - 1L, x)) == x) break
  parts <- strsplit(sprintf("%.*e", digits - 1L, abs(x)), "e")[[1]]
  d <- sub(".", "", parts[1], fixed = TRUE)
  n <- nchar(d)
  point <- as.integer(parts[2]) + 1L
  body <- if (point >= n && point <= 16) paste0(d, strrep("0", point - n), ".0")
    else if (point > 0 && point <= 16) paste0(substr(d, 1, point), ".", substring(d, point + 1))
    else if (point > -5 && point <= 0) paste0("0.", strrep("0", -point), d)
    else if (n == 1) paste0(d, "e", point - 1L)
    else paste0(substr(d, 1, 1), ".", substring(d, 2), "e", point - 1L)
  paste0(if (x < 0) "-", body)
}

# The probabilistic Scorer for `scored` Fields from the saved Model: the
# Prior's log2 odds, and per Field the Match weight log2(m / u) of each level
# and, with term frequencies, log2 of its exact m and the SQL of its values.
probabilistic_scorer <- function(p, mapping, scored) {
  model <- fz_model(p)
  not_trained <- function() fz_abort("MODEL_NOT_TRAINED", "Train the probabilistic Model first.")
  if (is.null(model)) not_trained()
  fields <- lapply(scored, function(s) {
    f <- Filter(function(f) f$field == s$scoring$field, model$fields)
    if (length(f) == 0) not_trained()
    by_level <- vapply(MODEL_LEVELS, function(level) {
      l <- Filter(function(l) l$level == level, f[[1]]$levels)
      if (length(l) == 0) not_trained()
      log2(l[[1]]$m / l[[1]]$u)
    }, 0)
    exact_m <- Filter(function(l) l$level == "exact", f[[1]]$levels)[[1]]$m
    list(weights = by_level, term_frequency = if (isTRUE(s$scoring$termFrequency))
      list(m = log2(exact_m), values = values_sql(mapping, s$scoring$field)))
  })
  list(prior = log2(model$prior / (1 - model$prior)), fields = fields)
}

# SQL selecting, as `v`, Field `field`'s cleaned values in every Record.
values_sql <- function(mapping, field) {
  paste(sprintf("SELECT %s AS v FROM %s", sql_identifier(field), clean_table(mapping_ids(mapping$datasets))),
    collapse = " UNION ALL ")
}

# SQL for the Match weight of the `i`th scored Field under probabilistic
# scoring: 0 when missing.
field_weight_sql <- function(scorer, i, scored, x, y) {
  level <- comparison_sql(scored[[i]], x, y)$level
  w <- vapply(scorer$fields[[i]]$weights, rust_exp, "")
  tf <- scorer$fields[[i]]$term_frequency
  exact <- if (is.null(tf)) w[1] else sprintf("(%s - log2((SELECT count(*) FROM (%s) t WHERE t.v = %s.%s)::DOUBLE
                               / (SELECT count(v) FROM (%s) t)))",
    rust_exp(tf$m), tf$values, x, sql_identifier(scored[[i]]$scoring$field), tf$values)
  sprintf("CASE %s WHEN 'exact' THEN %s WHEN 'close' THEN %s
                          WHEN 'partial' THEN %s WHEN 'disagree' THEN %s
                          ELSE 0.0 END", level, exact, w[2], w[3], w[4])
}

# SQL for a pair's total Match weight: the Prior's log-odds plus each Field's.
match_weight_sql <- function(scorer, scored, x, y) {
  weights <- vapply(seq_along(scored), field_weight_sql, "", scorer = scorer, scored = scored, x = x, y = y)
  sprintf("%s + %s", rust_exp(scorer$prior), paste(weights, collapse = " + "))
}

# SQL for a pair's Score under probabilistic scoring: 100 times the posterior
# match probability; NULL when every Field is missing.
probabilistic_score_sql <- function(scored, scorer, x, y) {
  levels <- vapply(scored, function(f) comparison_sql(f, x, y)$level, "")
  sprintf("CASE WHEN %s THEN 100.0 / (1.0 + pow(2.0, -(%s))) END",
    paste(sprintf("(%s) <> 'missing'", levels), collapse = " OR "), match_weight_sql(scorer, scored, x, y))
}
