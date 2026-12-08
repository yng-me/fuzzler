golden <- function(name) fixture(file.path("golden", name))

# A project set up as golden.rs sets up `fuzzy_dedupe` or `fuzzy_link`, its
# fuzzy settings given through the fz_ constructors.
fuzzy_project <- function(link, env = parent.frame()) {
  p <- new_project(env = env)
  fz_import_csv(p, golden("fuzzy_a.csv"), "a")
  fz_import_csv(p, golden("fuzzy_b.csv"), "b")
  fields <- lapply(jsonlite::fromJSON(golden("fuzzy_fields.json"), simplifyVector = FALSE), function(f) {
    fz_field(f$name, f$fieldType, unlist(f$sourceA), if (link) unlist(f$sourceB) else character())
  })
  if (link) fz_choose_datasets(p, "a", "b") else fz_choose_datasets(p, "a")
  fz_save_mapping(p, fields)
  fz_save_exact_rules(p, fz_exact_rule("same id", "id"))
  s <- jsonlite::fromJSON(golden("fuzzy_settings.json"), simplifyVector = FALSE)
  blocking <- lapply(s$blockingRules, function(r) {
    keys <- lapply(r$keys, function(k) {
      fz_key(k$field, k$part, k$transform$kind, count = k$transform$count, metres = k$transform$metres)
    })
    do.call(fz_blocking_rule, c(list(r$name), keys, enabled = r$enabled))
  })
  comparisons <- lapply(s$comparisons, function(c) {
    distance <- if (is.list(c$comparator)) unlist(c$comparator$distance)
    fz_comparison(c$field, if (is.null(distance)) c$comparator else "distance", weight = c$weight,
      close = c$cutoffs$close, partial = c$cutoffs$partial, distance = distance, enabled = c$enabled,
      term_frequency = c$termFrequency)
  })
  hard <- lapply(s$hardRules, function(h) {
    fz_hard_rule(h$field, h$part, amount = h$condition$amount, enabled = h$enabled)
  })
  fz_save_fuzzy_settings(p, blocking, comparisons, hard, upper_threshold = s$upperThreshold,
    lower_threshold = s$lowerThreshold, keep_from = s$keepFrom, one_to_one = link, scoring = s$scoring)
  fz_apply_cleaning(p)
  p
}

# Rows of `sql` with every value as text, as the golden CSVs hold them.
as_text <- function(p, sql) {
  rows <- DBI::dbGetQuery(p$con, sql)
  rows[] <- lapply(rows, function(x) {
    x <- if (is.logical(x)) tolower(as.character(x)) else as.character(x)
    ifelse(is.na(x) | x == "", NA, x)
  })
  rows
}

expect_golden <- function(p, sql, file) {
  expected <- as_text(p, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file)))
  expect_equal(as_text(p, sql), expected, label = file)
}

for (link in c(FALSE, TRUE)) {
  name <- if (link) "fuzzy_link" else "fuzzy_dedupe"
  test_that(paste("fuzzy matching matches the Fuzzle engine:", name), {
    p <- fuzzy_project(link)
    file <- function(table) paste0(name, "_", table, ".csv")
    # The settings are stored byte for byte as the app stores them.
    expect_golden(p, "SELECT settings FROM fuzzy_settings", file("settings"))
    fz_run_matching(p)
    # Scores are read back through text, as the CSV holds them.
    expect_golden(p, "SELECT * EXCLUDE (rules, levels, blocks, score),
        round(score, 6)::VARCHAR AS score, array_to_string(rules, '|') AS rules,
        array_to_string(levels, '|') AS levels, array_to_string(blocks, '|') AS blocks
      FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT * FROM score_histogram ORDER BY bin", file("histogram"))
    expect_golden(p, "SELECT * FROM pair_bands ORDER BY ALL", file("pair_bands"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expected_summary <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    expected_summary$runTimeMs <- NULL
    summary <- fz_matching_summary(p)
    summary$runTimeMs <- NULL
    expect_equal(summary, expected_summary)
    expect_equal(DBI::dbGetQuery(p$con, "SELECT inputs FROM matching_run")$inputs, run$inputs)
  })
}
