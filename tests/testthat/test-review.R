# The review sessions the engine ran on the fuzzy fixtures (`review_*`
# fixtures), replayed in R: Verdicts, undo, then Match groups updated.

review_session <- function(link) {
  p <- fuzzy_project(link, env = parent.frame())
  fz_run_matching(p)
  counts <- if (link) {
    c(fz_set_verdicts(p, c(3, 7), c(3, 5), "matched"),
      fz_set_verdicts(p, 1, 1, "unmatched"),
      fz_set_verdicts(p, 9, 6, "uncertain"),
      fz_undo(p) * 0, # the engine's undo_decision() returns nothing
      fz_set_verdicts(p, 7, 5, "unmatched"),
      fz_undo(p, 1),
      fz_set_verdicts(p, 2, 2, NULL))[-4]
  } else {
    c(fz_set_verdicts(p, 6, 7, "matched"),
      fz_set_verdicts(p, c(8, 6), c(9, 7), "unmatched"),
      fz_undo(p, 2))
  }
  list(p = p, counts = counts)
}

for (link in c(FALSE, TRUE)) {
  name <- if (link) "review_link" else "review_dedupe"
  test_that(paste("review matches the Fuzzle engine:", name), {
    session <- review_session(link)
    p <- session$p
    file <- function(table) paste0(name, "_", table, ".csv")
    # The counts and statuses the engine printed for the same session.
    if (link) {
      expect_equal(session$counts, c(2, 1, 1, 1, 1, 0))
      expect_equal(fz_review_status(p), list(to_review = 2, uncertain = 0, matched = 0, unmatched = 2, pending = 2))
    } else {
      expect_equal(session$counts, c(1, 2, 2))
      expect_equal(fz_review_status(p), list(to_review = 1, uncertain = 0, matched = 1, unmatched = 0, pending = 1))
    }
    expect_golden(p, "SELECT * EXCLUDE (decided_at) FROM decisions ORDER BY seq", file("decisions"))
    fz_update_groups(p)
    expect_equal(fz_review_status(p)$pending, 0)
    expect_golden(p, "SELECT * EXCLUDE (decided_at) FROM verdicts ORDER BY ALL", file("verdicts"))
    expect_golden(p, "SELECT a, b, band, linked, lost_one_to_one FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT a, b FROM review_pairs ORDER BY a, b", file("review_pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT group_id, size, a_records, b_records, array_to_string(rules, '|') AS rules,
        round(lowest_score, 6)::VARCHAR AS lowest_score
      FROM group_summary ORDER BY group_id", file("group_summary"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expected <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    summary <- fz_matching_summary(p)
    expected$runTimeMs <- summary$runTimeMs <- NULL
    expect_equal(summary, expected)
  })
}

test_that("the Review queue lists Review pairs without a Verdict", {
  p <- fuzzy_project(FALSE)
  fz_run_matching(p)
  expect_equal(nrow(fz_review_pairs(p)), 2)
  fz_set_verdicts(p, 6, 7, "uncertain")
  expect_equal(as.data.frame(fz_review_pairs(p)[c("a", "b")]), data.frame(a = 8, b = 9), ignore_attr = TRUE)
  expect_equal(fz_decisions(p)$verdict, "uncertain")
  expect_match(fz_decisions(p)$decided_at, "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$")
})

test_that("review refuses what the engine refuses", {
  p <- new_project()
  expect_fuzzle_error(fz_set_verdicts(p, 1, 2, "matched"), "MATCHING_NOT_RUN")
  p <- fuzzy_project(FALSE)
  fz_run_matching(p)
  expect_fuzzle_error(fz_set_verdicts(p, 1, 2, "matched"), "PAIR_NOT_FOUND")
  expect_fuzzle_error(fz_set_verdicts(p, 6, 7, "yes"), "INVALID_VERDICT")
  expect_fuzzle_error(fz_undo(p), "NOTHING_TO_UNDO")
  fz_set_verdicts(p, 6, 7, "matched")
  fz_undo(p)
  expect_fuzzle_error(fz_undo(p, 1), "CANNOT_UNDO")
  expect_fuzzle_error(fz_undo(p, 2), "CANNOT_UNDO")
})

test_that("a new run keeps Verdicts and groups by them", {
  p <- fuzzy_project(FALSE)
  fz_run_matching(p)
  fz_set_verdicts(p, 6, 7, "matched")
  fz_run_matching(p)
  expect_true(DBI::dbGetQuery(p$con, "SELECT linked FROM match_pairs WHERE a = 6 AND b = 7")$linked)
  expect_equal(fz_review_status(p)$pending, 0)
})
