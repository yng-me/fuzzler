# Source ID checks and pair details the engine made on the fuzzy fixtures,
# under weighted and probabilistic scoring (`pair_details.json`), made again in R.

expected_details <- jsonlite::fromJSON(golden("pair_details.json"), simplifyVector = FALSE)

for (name in names(expected_details)) {
  test_that(paste("Source ID checks and pair details match the Fuzzle engine:", name), {
    expected <- expected_details[[name]]
    link <- endsWith(name, "link")
    settings <- if (startsWith(name, "probabilistic")) "probabilistic_settings.json" else "fuzzy_settings.json"
    p <- fuzzy_project(link, settings)
    fz_run_matching(p)
    check <- function(columns) {
      got <- fz_set_source_id(p, "a", columns)
      list(blankRows = got$blank_rows, duplicatedValues = got$duplicated_values)
    }
    expect_equal(check("postcode"), expected$checks$postcode, ignore_attr = TRUE)
    expect_equal(check(c("family", "given")), expected$checks$familyGiven, ignore_attr = TRUE)
    expect_equal(fz_datasets(p)$source_id_columns[[1]], c("family", "given"))
    expect_equal(check(character()), expected$checks$cleared, ignore_attr = TRUE)
    expect_equal(DBI::dbGetQuery(p$con, "SELECT source_id_columns FROM datasets WHERE id = 1")[[1]], "[]")
    fz_set_verdicts(p, expected$pairs[[2]][[1]], expected$pairs[[2]][[2]], "matched")
    for (i in seq_along(expected$pairs)) {
      pair <- expected$pairs[[i]]
      e <- expected$details[[i]]
      got <- fz_pair_details(p, pair[[1]], pair[[2]])
      na <- function(x, type = NA) if (is.null(x)) type else x
      expect_equal(got$score, na(e$score, NA_real_), tolerance = 1e-12)
      expect_equal(got$match_weight, na(e$matchWeight, NA_real_), tolerance = 1e-12)
      expect_equal(list(got$band, got$rules, got$blocks, got$vetoed, got$verdict, got$lost_one_to_one),
        list(e$band, as.character(unlist(e$rules)), as.character(unlist(e$blocks)), e$vetoed, na(e$verdict, NA_character_), e$lostOneToOne))
      expect_equal(is.na(got$decided_at), is.null(e$decidedAt))
      expect_equal(vapply(got$a[-1], as.character, ""), vapply(e$a$values, function(v) na(v, NA_character_), ""), ignore_attr = TRUE)
      expect_equal(vapply(got$b[-1], as.character, ""), vapply(e$b$values, function(v) na(v, NA_character_), ""), ignore_attr = TRUE)
      comparisons <- e$comparisons
      expect_equal(as.list(got$fields[c("field", "level", "similarity", "weight", "points", "match_weight")]), list(
        field = vapply(comparisons, `[[`, "", "field"), level = vapply(comparisons, `[[`, "", "level"),
        similarity = vapply(comparisons, function(c) na(c$similarity, NA_real_), 0),
        weight = vapply(comparisons, `[[`, 0, "weight"), points = vapply(comparisons, `[[`, 0, "points"),
        match_weight = vapply(comparisons, function(c) na(c$matchWeight, NA_real_), 0)), tolerance = 1e-12)
      expect_equal(got$fields$a, vapply(e$a$cleaned, function(v) na(v, NA_character_), ""))
    }
  })
}

test_that("Source ID and pair details refuse what the engine refuses", {
  p <- fuzzy_project(FALSE)
  expect_fuzzle_error(fz_set_source_id(p, "a", "nope"), "COLUMN_NOT_FOUND")
  expect_fuzzle_error(fz_set_source_id(p, "a", c("id", "id")), "DUPLICATE_COLUMN")
  expect_fuzzle_error(fz_pair_details(p, 6, 7), "MATCHING_NOT_RUN")
  fz_run_matching(p)
  expect_fuzzle_error(fz_pair_details(p, 1, 2), "PAIR_NOT_FOUND")
})
