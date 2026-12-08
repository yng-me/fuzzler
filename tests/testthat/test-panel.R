# The Panel runs the engine made on the fuzzy fixtures and a third Wave
# (`panel_*` fixtures), made again in R: a Link project turned into a Panel,
# a third Wave added with Panel ID columns, run; then, for the weighted run,
# a Verdict splitting a member and a second run.

panel_project <- function(exact_only, env = parent.frame()) {
  p <- fuzzy_project(TRUE, env = env)
  if (exact_only) DBI::dbExecute(p$con, "DELETE FROM fuzzy_settings")
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", as.Date("2023-01-01"), panel_id_column = "pid")
  fz_choose_waves(p, waves)
  fz_apply_cleaning(p)
  fz_run_matching(p)
  p
}

expect_panel_run <- function(p, name) {
  file <- function(table) paste0(name, "_", table, ".csv")
  expect_golden(p, "SELECT dataset_a, dataset_b, a, b, array_to_string(rules, '|') AS rules, round(score, 9)::VARCHAR AS score,
      array_to_string(levels, '|') AS levels, vetoed, band, array_to_string(blocks, '|') AS blocks, linked, lost_one_to_one
    FROM match_pairs ORDER BY ALL", file("pairs"))
  expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
  expect_golden(p, "SELECT group_id, size, a_records, b_records, array_to_string(rules, '|') AS rules,
      round(lowest_score, 6)::VARCHAR AS lowest_score FROM group_summary ORDER BY group_id", file("group_summary"))
  expect_golden(p, "SELECT * FROM panel_ids ORDER BY dataset, record_id", file("panel_ids"))
  expect_golden(p, "SELECT * EXCLUDE (changed_at) FROM panel_id_changes ORDER BY seq", file("panel_id_changes"))
  expect_golden(p, "SELECT * FROM panel_id_next", file("panel_id_next"))
  expect_golden(p, "SELECT * FROM score_histogram ORDER BY ALL", file("histogram"))
  run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
  expected <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
  # R stores no links for the next run to keep.
  expected$panelLinks <- lapply(expected$panelLinks, function(l) modifyList(l, list(kept = FALSE)))
  summary <- fz_matching_summary(p)
  expected$runTimeMs <- summary$runTimeMs <- NULL
  expect_equal(summary, expected)
}

test_that("a Panel's Mapping is the engine's", {
  p <- fuzzy_project(TRUE)
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", "2023-01-01", panel_id_column = "pid")
  fz_choose_waves(p, waves)
  expect_identical(query_value(p$con, "SELECT mapping FROM mapping"), readLines(golden("panel_mapping.json"), warn = FALSE))
  expect_equal(fz_cleaning_status(p), "out_of_date")
})

test_that("a weighted Panel run matches the Fuzzle engine, then keeps its Panel IDs", {
  p <- panel_project(FALSE)
  expect_panel_run(p, "panel_weighted_run1")
  expect_equal(nrow(fz_panel_ids(p)), 27)
  # John Smith of Wave 2 and Wave 3 judged apart, then run again.
  DBI::dbExecute(p$con, "INSERT INTO verdicts VALUES (2, 3, 5, 3, 'unmatched', '2026-01-01T00:00:00Z', NULL)")
  fz_run_matching(p)
  expect_panel_run(p, "panel_weighted_run2")
  expect_equal(fz_panel_id_changes(p)$reason, c("broughtInClash", "split"))
})

test_that("an Exact-rules-only Panel run matches the Fuzzle engine", {
  expect_panel_run(panel_project(TRUE), "panel_exact_run1")
})

test_that("Panels refuse what the engine refuses", {
  p <- fuzzy_project(TRUE)
  fz_import_csv(p, golden("panel_c.csv"), "c")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"))), "TOO_FEW_WAVES")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2020-01-01"))), "WAVE_DATE_TAKEN")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("a", "2021-01-01"))), "DATASET_IN_TWO_WAVES")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2021-01-01", panel_id_column = "nope"))), "COLUMN_NOT_FOUND")
  fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2021-01-01")))
  expect_fuzzle_error(fz_convert_to_panel(p, "2020-01-01", "2021-01-01"), "NOT_A_LINK")
  fz_apply_cleaning(p)
  fz_run_matching(p)
  expect_fuzzle_error(fz_choose_datasets(p, "a"), "PANEL_CANNOT_GO_BACK")
  expect_fuzzle_error(fz_review_status(p), "PANEL_NOT_SUPPORTED")
})
