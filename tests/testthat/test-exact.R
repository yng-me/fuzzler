golden <- function(name) fixture(file.path("golden", name))

# A project set up as golden.rs sets up `exact_dedupe` or `exact_link`.
exact_project <- function(link, env = parent.frame()) {
  p <- new_project(env = env)
  fz_import_csv(p, golden("exact_a.csv"), "a")
  fz_import_csv(p, golden("exact_b.csv"), "b")
  fields <- lapply(jsonlite::fromJSON(golden("exact_fields.json"), simplifyVector = FALSE), function(f) {
    fz_field(f$name, f$fieldType, unlist(f$sourceA), if (link) unlist(f$sourceB) else character())
  })
  if (link) fz_choose_datasets(p, "a", "b") else fz_choose_datasets(p, "a")
  fz_save_mapping(p, fields)
  rules <- lapply(jsonlite::fromJSON(golden("exact_rules.json"), simplifyVector = FALSE), function(r) {
    do.call(fz_exact_rule, c(list(r$name), lapply(r$terms, function(t) fz_term(t$field, t$part)), enabled = r$enabled))
  })
  fz_save_exact_rules(p, rules)
  fz_save_match_settings(p, common_value_limit = 2, large_group_size = 2)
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
  name <- if (link) "exact_link" else "exact_dedupe"
  test_that(paste("exact matching matches the Fuzzle engine:", name), {
    p <- exact_project(link)
    fz_run_matching(p)
    file <- function(table) paste0(name, "_", table, ".csv")
    expect_golden(p, "SELECT * EXCLUDE (rules, levels, blocks), array_to_string(rules, '|') AS rules
      FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT * EXCLUDE (rules), array_to_string(rules, '|') AS rules
      FROM group_summary ORDER BY group_id", file("group_summary"))
    expect_golden(p, "SELECT * FROM pair_bands ORDER BY ALL", file("pair_bands"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expected_summary <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    expected_summary$runTimeMs <- NULL
    summary <- fz_matching_summary(p)
    summary$runTimeMs <- NULL
    expect_equal(summary, expected_summary)
    # The inputs are stored byte for byte as the app stores them.
    expect_equal(DBI::dbGetQuery(p$con, "SELECT inputs FROM matching_run")$inputs, run$inputs)
  })
}

test_that("matching needs Cleaning applied and up to date, and a rule", {
  p <- new_project()
  fz_import_csv(p, golden("exact_a.csv"), "a")
  fz_choose_datasets(p, "a")
  fz_save_mapping(p, fz_field("id", "id", "id"))
  expect_fuzzle_error(fz_run_matching(p), "CLEANING_NOT_APPLIED")
  fz_apply_cleaning(p)
  expect_fuzzle_error(fz_run_matching(p), "NO_RULES")
  fz_save_exact_rules(p, fz_exact_rule("id", "id", enabled = FALSE))
  expect_fuzzle_error(fz_run_matching(p), "NO_RULES")
  fz_save_mapping(p, fz_field("id", "id", "id", cleaning = list(fz_step_trim())))
  fz_save_exact_rules(p, fz_exact_rule("id", "id"))
  expect_fuzzle_error(fz_run_matching(p), "CLEANING_OUT_OF_DATE")
})

test_that("the matching status follows the rules, settings and Cleaning", {
  p <- exact_project(FALSE)
  expect_equal(fz_matching_status(p), "not_run")
  expect_null(fz_matching_summary(p))
  fz_run_matching(p)
  expect_equal(fz_matching_status(p), "up_to_date")
  fz_save_match_settings(p, common_value_limit = 3, large_group_size = 2)
  expect_equal(fz_matching_status(p), "out_of_date")
  fz_run_matching(p)
  expect_equal(fz_matching_status(p), "up_to_date")
  # With the limit at 3, the id A1 (on three Records) is no longer too common.
  expect_equal(fz_matched_pairs(p)$rules[[1]], c("same id", "family and dob", "same email"))
  fz_save_exact_rules(p, fz_exact_rule("id", "id"))
  expect_equal(fz_matching_status(p), "out_of_date")
})

test_that("invalid Exact rules are refused and the saved ones kept", {
  p <- exact_project(FALSE)
  before <- fz_exact_rules(p)
  expect_fuzzle_error(fz_save_exact_rules(p, fz_exact_rule(" ", "id")), "RULE_INVALID")
  expect_fuzzle_error(fz_save_exact_rules(p, list(fz_exact_rule("x", "id"), fz_exact_rule("X", "dob"))), "RULE_INVALID")
  expect_fuzzle_error(fz_save_exact_rules(p, fz_exact_rule("x")), "RULE_INVALID")
  expect_fuzzle_error(fz_save_exact_rules(p, fz_exact_rule("x", "nope")), "RULE_INVALID")
  expect_fuzzle_error(fz_save_exact_rules(p, fz_exact_rule("x", fz_term("id", "year"))), "RULE_INVALID")
  expect_equal(fz_exact_rules(p), before)
  # A switched-off rule may have no terms.
  fz_save_exact_rules(p, fz_exact_rule("later", enabled = FALSE))
  expect_equal(length(fz_exact_rules(p)), 1)
})

test_that("a run leaves no temporary tables behind", {
  p <- exact_project(TRUE)
  fz_run_matching(p)
  temps <- DBI::dbGetQuery(p$con, "SELECT table_name FROM duckdb_tables() WHERE temporary")$table_name
  expect_equal(temps, character())
})
