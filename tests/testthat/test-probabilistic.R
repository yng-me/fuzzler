# The fuzzy fixtures under probabilistic scoring, with term frequencies on
# email, against what the engine made of them (`probabilistic_*` fixtures).

for (link in c(FALSE, TRUE)) {
  name <- if (link) "probabilistic_link" else "probabilistic_dedupe"
  test_that(paste("probabilistic scoring matches the Fuzzle engine:", name), {
    p <- fuzzy_project(link, "probabilistic_settings.json")
    file <- function(table) paste0(name, "_", table, ".csv")
    fz_run_matching(p)
    expected <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("model"))))
    # Training inputs are compared as text, so the app reuses a Model R trained.
    expect_equal(DBI::dbGetQuery(p$con, "SELECT inputs FROM trained_model")$inputs, expected$inputs)
    expect_equal(fz_model(p), jsonlite::fromJSON(expected$model, simplifyVector = FALSE), tolerance = 1e-9)
    # Written as serde_json writes it, when EM ends on the same doubles.
    expect_equal(DBI::dbGetQuery(p$con, "SELECT model FROM trained_model")$model, expected$model)
    expect_golden(p, "SELECT * EXCLUDE (rules, levels, blocks, score),
        round(score, 6)::VARCHAR AS score, array_to_string(rules, '|') AS rules,
        array_to_string(levels, '|') AS levels, array_to_string(blocks, '|') AS blocks
      FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT * FROM score_histogram ORDER BY bin", file("histogram"))
  })
}

test_that("a Model trained from the same inputs is kept", {
  p <- fuzzy_project(FALSE, "probabilistic_settings.json")
  model <- fz_train_model(p)
  expect_equal(model$fields[[1]]$field, "id")
  expect_equal(vapply(model$fields[[1]]$levels, `[[`, "", "level"), c("exact", "close", "partial", "disagree"))
  saved <- DBI::dbGetQuery(p$con, "SELECT * FROM trained_model")
  fz_run_matching(p)
  expect_equal(DBI::dbGetQuery(p$con, "SELECT * FROM trained_model"), saved)
  expect_true(DBI::dbGetQuery(p$con, "SELECT reused FROM run_stages WHERE kind = 'matching' AND name = 'Training'")$reused)
})

test_that("scoring needs a Model covering every compared Field", {
  p <- fuzzy_project(FALSE, "probabilistic_settings.json")
  fz_train_model(p)
  DBI::dbExecute(p$con, "UPDATE trained_model SET model = '{\"prior\":0.1,\"fields\":[]}'")
  expect_fuzzle_error(fz_run_matching(p), "MODEL_NOT_TRAINED")
})

test_that("serde_f64() writes doubles as serde_json does", {
  expect_equal(vapply(c(1, 0.1, 1e-6, 1.5e-5, 123.25, 1e16, 1e17, -0.25, 1 / 3, jsonlite::parse_json("0.9807692307692307")), serde_f64, ""),
    c("1.0", "0.1", "1e-6", "0.000015", "123.25", "1e16", "1e17", "-0.25", "0.3333333333333333", "0.9807692307692307"))
})
