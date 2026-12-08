# Column profiles and Field suggestions the engine made (`suggest.json`).

suggest_project <- function(env = parent.frame()) {
  p <- new_project(env = env)
  for (name in c("fuzzy_a", "fuzzy_b", "suggest_a", "suggest_b")) fz_import_csv(p, golden(paste0(name, ".csv")), name)
  p
}

# The engine's suggestions went through serde_json's Value, which sorts keys.
as_engine <- function(fields) sort_keys(from_json(to_json(lapply(fields, unclass))))

test_that("profiles and suggestions match the Fuzzle engine", {
  expected <- sort_keys(jsonlite::fromJSON(golden("suggest.json"), simplifyVector = FALSE))
  p <- suggest_project()
  expect_equal(as_engine(fz_suggest_fields(p, "suggest_a", "suggest_b")), expected$unprofiled$link_sa_sb)
  # approxDistinct is DuckDB's HyperLogLog estimate, which changed between the
  # app's DuckDB (1.5) and R's (2.0), so it is left out; everything else is
  # compared as stored.
  without_estimate <- function(json) lapply(from_json(json), function(x) x[names(x) != "approxDistinct"])
  for (name in names(expected$profiles)) {
    profile <- fz_profile(p, name)
    stored <- query_value(p$con, "SELECT profile FROM dataset_profiles WHERE dataset_id = ?", list(dataset_id(p, name)))
    expect_identical(without_estimate(stored), without_estimate(expected$profiles[[name]]), label = name)
  }
  expect_equal(profile$value_kind[profile$name == "Joined"], "date")
  expect_equal(profile$top_values[[1]]$count, c(1, 1, 1))
  fz_set_source_id(p, "suggest_a", "ref_no")
  s <- expected$suggestions
  # The app's estimate counts 9 distinct ages of 9 filled, so it suggests an
  # ID; R's counts 8 (as there are), so it suggests free text.
  dedupe_fa <- s$dedupe_fa
  dedupe_fa[[14]] <- as_engine(list(fz_field("age", "freeText", a = "age")))[[1]]
  expect_equal(as_engine(fz_suggest_fields(p, "fuzzy_a")), dedupe_fa)
  expect_equal(as_engine(fz_suggest_fields(p, "fuzzy_a", "fuzzy_b")), s$link_fa_fb)
  expect_equal(as_engine(fz_suggest_fields(p, "suggest_a")), s$dedupe_sa)
  expect_equal(as_engine(fz_suggest_fields(p, "suggest_a", "suggest_b")), s$link_sa_sb)
  expect_equal(as_engine(fz_suggest_fields(p, "suggest_b", "suggest_a")), s$link_sb_sa)
})

test_that("repeated suggested names are numbered", {
  p <- new_project()
  fz_import_data_frame(p, data.frame(`First Name` = "a", forename = "b", check.names = FALSE), "x")
  expect_equal(vapply(fz_suggest_fields(p, "x"), `[[`, "", "name"), c("given_name", "given_name_2"))
})
