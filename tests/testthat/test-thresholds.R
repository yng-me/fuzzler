# The threshold moves the engine made on the fuzzy fixtures
# (`thresholds_*` fixtures), replayed in R.

for (link in c(FALSE, TRUE)) {
  name <- if (link) "thresholds_link" else "thresholds_dedupe"
  test_that(paste("moving thresholds matches the Fuzzle engine:", name), {
    p <- fuzzy_project(link)
    fz_run_matching(p)
    file <- function(table) paste0(name, "_", table, ".csv")
    # The counts the engine printed for the same session.
    if (link) {
      fz_set_verdicts(p, 9, 6, "matched")
      expect_equal(fz_band_counts(p, 70, 25), list(matched = 9, review = 1, nonMatch = 3))
      fz_apply_thresholds(p, 95, 60)
      expect_equal(fz_band_counts(p, 60, 30), list(matched = 10, review = 0, nonMatch = 3))
    } else {
      expect_equal(fz_band_counts(p, 90, 30), list(matched = 0, review = 2, nonMatch = 2))
      fz_apply_thresholds(p, 90, 30)
    }
    expect_fuzzle_error(fz_band_counts(p, 80, 10), "BELOW_FLOOR")
    expect_golden(p, "SELECT a, b, band, linked, lost_one_to_one FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT * FROM pair_bands ORDER BY ALL", file("pair_bands"))
    expect_golden(p, "SELECT a, b FROM review_pairs ORDER BY a, b", file("review_pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    # Settings and run inputs are stored byte for byte as the app stores them.
    expect_golden(p, "SELECT settings FROM fuzzy_settings", file("settings"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expect_equal(DBI::dbGetQuery(p$con, "SELECT inputs FROM matching_run")$inputs, run$inputs)
    expected <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    summary <- fz_matching_summary(p)
    expected$runTimeMs <- summary$runTimeMs <- NULL
    expect_equal(summary, expected)
    expect_equal(fz_matching_status(p), "up_to_date")
  })
}

test_that("thresholds are checked", {
  p <- fuzzy_project(FALSE)
  fz_run_matching(p)
  expect_fuzzle_error(fz_apply_thresholds(p, 101, 50), "SETTINGS_INVALID")
  expect_fuzzle_error(fz_apply_thresholds(p, 50, 60), "SETTINGS_INVALID")
  expect_fuzzle_error(fz_apply_thresholds(p, 80.5, 60), "SETTINGS_INVALID")
})
