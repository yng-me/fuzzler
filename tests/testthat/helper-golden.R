golden <- function(name) fixture(file.path("golden", name))

# A project set up as golden.rs sets up `fuzzy_dedupe` or `fuzzy_link`, its
# fuzzy settings given through the fz_ constructors.
fuzzy_project <- function(link, settings = "fuzzy_settings.json", env = parent.frame()) {
  p <- new_project(env = env)
  fz_import_csv(p, golden("fuzzy_a.csv"), "a")
  fz_import_csv(p, golden("fuzzy_b.csv"), "b")
  fields <- lapply(jsonlite::fromJSON(golden("fuzzy_fields.json"), simplifyVector = FALSE), function(f) {
    fz_field(f$name, f$fieldType, unlist(f$sourceA), if (link) unlist(f$sourceB) else character())
  })
  if (link) fz_choose_datasets(p, "a", "b") else fz_choose_datasets(p, "a")
  fz_save_mapping(p, fields)
  fz_save_exact_rules(p, fz_exact_rule("same id", "id"))
  s <- jsonlite::fromJSON(golden(settings), simplifyVector = FALSE)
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

