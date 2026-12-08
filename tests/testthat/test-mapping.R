people_project <- function(env = parent.frame()) {
  p <- new_project(env = env)
  fz_import_csv(p, fixture("people.csv"), "people")
  fz_import_csv(p, fixture("people.tsv"), "people_tsv")
  p
}

test_that("a saved mapping is returned after reopening", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  fz_import_csv(p, fixture("people.csv"), "people")
  fz_import_csv(p, fixture("people.tsv"), "people_tsv")
  fz_choose_datasets(p, "people", "people_tsv")
  fields <- list(
    fz_field("given", "given_name", a = "given_name", b = "given_name"),
    fz_field("dob", "date", a = "dob")
  )
  fz_save_mapping(p, fields)
  fz_close_project(p)
  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  m <- fz_mapping(p)
  expect_equal(m$datasets, list(mode = "link", a = 1L, b = 2L))
  expect_equal(lapply(m$fields, unclass), lapply(fields, unclass))
})

test_that("a project has no mapping until datasets are chosen", {
  p <- people_project()
  expect_null(fz_mapping(p))
  expect_fuzzle_error(fz_save_mapping(p, list()), "NO_MAPPING")
})

test_that("two fields with the same name, ignoring case, are refused", {
  p <- people_project()
  fz_choose_datasets(p, "people")
  expect_fuzzle_error(fz_save_mapping(p, list(fz_field("dob", "date", "dob"), fz_field("DOB", "date", "dob"))),
    "FIELD_NAME_TAKEN")
})

test_that("a source column the dataset lacks is refused and the saved mapping kept", {
  p <- people_project()
  fz_choose_datasets(p, "people")
  fz_save_mapping(p, fz_field("dob", "date", "dob"))
  expect_fuzzle_error(fz_save_mapping(p, fz_field("dob", "date", "date_of_birth")), "COLUMN_NOT_FOUND")
  expect_equal(fz_mapping(p)$fields[[1]]$sourceA, list("dob"))
})

test_that("a missing dataset or linking a dataset to itself is refused", {
  p <- people_project()
  expect_fuzzle_error(fz_choose_datasets(p, 99), "DATASET_NOT_FOUND")
  expect_fuzzle_error(fz_choose_datasets(p, "people", "people"), "DATASET_NOT_FOUND")
})

test_that("choosing other datasets keeps fields and clears sources they lack", {
  p <- people_project()
  fz_choose_datasets(p, "people", "people_tsv")
  fz_save_mapping(p, list(
    fz_field("given", "given_name", a = "given_name", b = "given_name"),
    fz_field("dob", "date", a = "dob", b = "given_name")
  ))
  # people.tsv has no dob: swapping the sides clears A's dob source.
  fz_choose_datasets(p, "people_tsv", "people")
  m <- fz_mapping(p)
  expect_equal(m$datasets, list(mode = "link", a = 2L, b = 1L))
  expect_equal(m$fields[[1]]$sourceA, list("given_name"))
  expect_equal(m$fields[[2]]$sourceA, list())
  expect_equal(m$fields[[2]]$sourceB, list("given_name"))
  fz_choose_datasets(p, "people")
  expect_equal(fz_mapping(p)$fields[[1]]$sourceB, list())
})

test_that("an invalid regular expression is refused", {
  p <- people_project()
  fz_choose_datasets(p, "people")
  expect_fuzzle_error(fz_save_mapping(p, fz_field("x", "free_text", "id",
    cleaning = list(fz_step_replace("([", "", regex = TRUE)))), "INVALID_PATTERN")
})

test_that("an unknown cleaning step is refused", {
  p <- people_project()
  fz_choose_datasets(p, "people")
  nope <- structure(list(enabled = TRUE, step = "nope"), class = "fuzzle_step")
  expect_fuzzle_error(fz_save_mapping(p, fz_field("x", "free_text", "id", cleaning = list(nope))),
    "UNKNOWN_CLEANING_STEP")
})

test_that("saving a mapping fits the Exact rules to its Fields", {
  p <- people_project()
  fz_choose_datasets(p, "people")
  fz_save_mapping(p, list(fz_field("dob", "date", "dob"), fz_field("id", "id", "id")))
  DBI::dbExecute(p$con, "UPDATE exact_rules SET rules = ?", params = list(
    '[{"name":"dob","enabled":true,"terms":[{"field":"dob","part":"year"}]},{"name":"both","enabled":true,"terms":[{"field":"id","part":null},{"field":"dob","part":null}]}]'))
  fz_save_mapping(p, fz_field("id", "id", "id"))
  expect_equal(DBI::dbGetQuery(p$con, "SELECT rules FROM exact_rules")$rules,
    '[{"name":"dob","enabled":false,"terms":[]},{"name":"both","enabled":true,"terms":[{"field":"id","part":null}]}]')
})

test_that("field types are given in snake_case or the app's camelCase", {
  expect_equal(fz_field("a", "person_name")$fieldType, "personName")
  expect_equal(fz_field("a", "areaCode")$fieldType, "areaCode")
  expect_fuzzle_error(fz_field("a", "nope"), "UNKNOWN_FIELD_TYPE")
})
