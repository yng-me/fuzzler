# The Labels and Evaluations the engine made on the fuzzy fixtures, with a
# Source ID on Dataset a and some Verdicts (`evaluation_*.json`), made again in R.

for (link in c(FALSE, TRUE)) {
  name <- if (link) "evaluation_link" else "evaluation_dedupe"
  test_that(paste("Labels and Evaluation match the Fuzzle engine:", name), {
    expected <- jsonlite::fromJSON(golden(paste0(name, ".json")), simplifyVector = FALSE)
    p <- fuzzy_project(link)
    fz_set_source_id(p, "a", "id")
    fz_run_matching(p)
    imported <- fz_import_labels(p, golden(if (link) "labels_link.csv" else "labels_dedupe.csv"))
    expect_equal(imported, list(labels = expected$imported$labels,
      records_not_found = expected$imported$recordsNotFound, invalid_rows = expected$imported$invalidRows))
    if (link) {
      fz_set_verdicts(p, c(1, 10), c(1, 7), "unmatched")
      fz_set_verdicts(p, 3, 3, "matched")
    } else {
      fz_set_verdicts(p, 6, 7, "matched")
    }
    expect_equal(fz_evaluate(p), engine_evaluation(expected$atRun), ignore_attr = TRUE)
    expect_equal(fz_evaluate(p, 60, 30), engine_evaluation(expected$at60_30), ignore_attr = TRUE)
  })
}

test_that("Labels need a Mapping and the right columns", {
  p <- new_project()
  expect_fuzzle_error(fz_import_labels(p, golden("labels_link.csv")), "NO_MAPPING")
  p <- fuzzy_project(FALSE)
  expect_fuzzle_error(fz_import_labels(p, text_file(c("x,y", "1,2"))), "LABELS_INVALID")
  fz_run_matching(p)
  expect_fuzzle_error(fz_evaluate(p, 80, 10), "BELOW_FLOOR")
})
