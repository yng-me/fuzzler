# Templates the engine saved from the fuzzy projects and the Household
# Panel, and what it stored on loading them across modes (`template_*`).

household_panel <- function(env = parent.frame()) {
  p <- fuzzy_project(TRUE, env = env)
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", "2023-01-01", panel_id_column = "pid")
  fz_choose_waves(p, lapply(waves, function(w) modifyList(w, list(householdColumn = if (w$dataset == 2) "dist" else "district"))))
  p
}

without_fuzzy <- function(p) {
  DBI::dbExecute(p$con, "DELETE FROM fuzzy_settings")
  p
}

expect_template <- function(p, name) {
  path <- tempfile(fileext = ".json")
  fz_save_template(p, path)
  expect_identical(readChar(path, file.size(path), useBytes = TRUE),
    readChar(golden(name), file.size(golden(name)), useBytes = TRUE), label = name)
}

test_that("saved Templates are the engine's, byte for byte", {
  expect_template(fuzzy_project(TRUE), "template_link.json")
  expect_template(without_fuzzy(fuzzy_project(FALSE)), "template_dedupe.json")
  expect_template(household_panel(), "template_panel.json")
})

expect_loaded <- function(p, template, name) {
  expected <- jsonlite::fromJSON(golden(name), simplifyVector = FALSE)
  loaded <- fz_load_template(p, golden(template))
  stored <- function(sql) query_value(p$con, sql)
  expect_identical(stored("SELECT mapping FROM mapping"), expected$mapping)
  expect_identical(stored("SELECT rules FROM exact_rules"), expected$rules)
  expect_identical(stored("SELECT settings FROM fuzzy_settings"), expected$fuzzy)
  expect_identical(stored("SELECT settings FROM match_settings"), expected$match)
  missing <- expected$load$missing
  expect_equal(loaded$missing$field, vapply(missing, `[[`, "", "field"))
  expect_equal(loaded$missing$side, vapply(missing, `[[`, "", "side"))
  expect_equal(loaded$missing$wave, vapply(missing, function(m) if (is.null(m$wave)) NA_real_ else m$wave, 0))
  expect_equal(unclass(loaded$missing$columns), lapply(missing, function(m) as.character(unlist(m$columns))))
}

test_that("a Panel's Template loads onto a Link as the engine loads it", {
  expect_loaded(without_fuzzy(fuzzy_project(TRUE)), "template_panel.json", "template_load_link.json")
})

test_that("a Link's Template loads onto a Panel as the engine loads it", {
  p <- without_fuzzy(fuzzy_project(TRUE))
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[3]] <- fz_wave("c", "2023-01-01", household_column = "ward")
  fz_choose_waves(p, waves)
  expect_loaded(p, "template_link.json", "template_load_panel.json")
})

test_that("Templates refuse what the engine refuses", {
  p <- new_project()
  expect_fuzzle_error(fz_save_template(p, tempfile()), "NO_MAPPING")
  p <- fuzzy_project(TRUE)
  expect_fuzzle_error(fz_load_template(p, text_file("not json")), "NOT_A_TEMPLATE")
  expect_fuzzle_error(fz_load_template(p, text_file('{"fuzzleTemplate":1,"mode":"link"}')), "NOT_A_TEMPLATE")
  expect_fuzzle_error(fz_load_template(p, text_file('{"fuzzleTemplate":3}')), "TEMPLATE_TOO_NEW")
})
