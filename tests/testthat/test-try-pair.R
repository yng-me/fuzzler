# Pairs the engine tried on the fuzzy projects (`try_pair.json`): under the
# saved weighted settings, a draft with lower thresholds, deduplicating, and
# probabilistic scoring.

expect_trials <- function(p, trials, settings = fz_fuzzy_settings(p)) {
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  for (t in trials) {
    got <- fz_try_pair(p, t$a, t$b, settings)
    e <- t$trial
    label <- sprintf("pair %s-%s", t$a, t$b)
    expect_equal(got$band, e$band, label = label)
    expect_equal(got$vetoed, e$vetoed, label = label)
    expect_equal(got$score, num(e$score), tolerance = 1e-9, label = label)
    expect_equal(got$match_weight, num(e$matchWeight), tolerance = 1e-9, label = label)
    f <- e$fields
    text <- function(x) if (is.null(x)) NA_character_ else x
    expect_equal(got$fields$field, vapply(f, `[[`, "", "field"), label = label)
    expect_equal(got$fields$a, vapply(f, function(x) text(x$a), ""), label = label)
    expect_equal(got$fields$b, vapply(f, function(x) text(x$b), ""), label = label)
    expect_equal(got$fields$level, vapply(f, `[[`, "", "level"), label = label)
    expect_equal(got$fields$similarity, vapply(f, function(x) num(x$similarity), 0), tolerance = 1e-9, label = label)
    expect_equal(got$fields$weight, vapply(f, function(x) num(x$weight), 0), label = label)
    expect_equal(got$fields$points, vapply(f, function(x) num(x$points), 0), tolerance = 1e-9, label = label)
    expect_equal(got$fields$match_weight, vapply(f, function(x) num(x$matchWeight), 0), tolerance = 1e-9, label = label)
  }
}

expected <- function() jsonlite::fromJSON(golden("try_pair.json"), simplifyVector = FALSE)

test_that("trying pairs scores them as the Fuzzle engine does", {
  e <- expected()
  p <- fuzzy_project(TRUE)
  expect_trials(p, e$link)
  draft <- fz_fuzzy_settings(p)
  draft$upperThreshold <- 60L
  draft$lowerThreshold <- 30L
  expect_trials(p, e$draft, draft)
  expect_trials(fuzzy_project(FALSE), e$dedupe)
  p <- fuzzy_project(TRUE, "probabilistic_settings.json")
  fz_train_model(p)
  expect_trials(p, e$probabilistic)
})

test_that("trying a pair refuses what the engine refuses", {
  p <- fuzzy_project(TRUE)
  expect_fuzzle_error(fz_try_pair(p, 1, 99), "RECORD_NOT_FOUND")
  expect_fuzzle_error(fz_try_pair(p, 1, 1, NULL), "NO_FUZZY_SETTINGS")
  fz_convert_to_panel(p, "2020-01-01", "2021-01-01")
  fz_apply_cleaning(p)
  expect_fuzzle_error(fz_try_pair(p, 1, 1), "NOT_YET_FOR_PANELS")
})
