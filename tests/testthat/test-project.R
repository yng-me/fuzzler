test_that("a created project reopens at the current schema version", {
  path <- tempfile(fileext = ".fuzzle")
  fz_close_project(fz_create_project(path))
  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  expect_equal(DBI::dbGetQuery(p$con, "SELECT version FROM schema_version")$version, 18)
})

test_that("create adds the .fuzzle extension when missing", {
  base <- tempfile("people")
  p <- fz_create_project(base)
  on.exit(fz_close_project(p))
  expect_true(file.exists(paste0(base, ".fuzzle")))
  expect_equal(basename(p$path), basename(paste0(base, ".fuzzle")))
})

test_that("create refuses an existing file", {
  path <- text_file("x", ".fuzzle")
  expect_fuzzle_error(fz_create_project(path), "PROJECT_EXISTS")
})

test_that("a text file is not a Fuzzle project", {
  path <- text_file(c("name,dob", "Ada,1815-12-10"), ".fuzzle")
  expect_fuzzle_error(fz_open_project(path), "NOT_A_FUZZLE_PROJECT")
})

test_that("a plain DuckDB file is not a Fuzzle project", {
  path <- tempfile(fileext = ".fuzzle")
  drv <- duckdb::duckdb(path, shared_home = FALSE)
  con <- DBI::dbConnect(drv)
  DBI::dbExecute(con, "CREATE TABLE people (name VARCHAR)")
  DBI::dbDisconnect(con)
  duckdb::duckdb_shutdown(drv)
  expect_fuzzle_error(fz_open_project(path), "NOT_A_FUZZLE_PROJECT")
})

test_that("a Sealed or Locked project's plain file is refused", {
  path <- text_file('{"fuzzleSealed": 1}', ".fuzzle")
  expect_fuzzle_error(fz_open_project(path), "PROJECT_SEALED_OR_LOCKED")
})

test_that("a file that starts with `{` but is not JSON is not taken for a Sealed project", {
  # A database's checksum makes its first byte `{` about once in 256 files.
  path <- tempfile(fileext = ".fuzzle")
  writeBin(c(charToRaw("{"), as.raw(c(0, 1, 2, 255))), path)
  expect_fuzzle_error(fz_open_project(path), "NOT_A_FUZZLE_PROJECT")
})

test_that("a project already open in this session is locked", {
  p <- new_project("people")
  expect_fuzzle_error(fz_open_project(p$path), "PROJECT_LOCKED")
})

test_that("projects from other versions are refused", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  DBI::dbExecute(p$con, "UPDATE schema_version SET version = 999")
  fz_close_project(p)
  expect_fuzzle_error(fz_open_project(path), "PROJECT_TOO_NEW")

  p <- fz_create_project(path2 <- tempfile(fileext = ".fuzzle"))
  DBI::dbExecute(p$con, "UPDATE schema_version SET version = 12")
  fz_close_project(p)
  expect_fuzzle_error(fz_open_project(path2), "PROJECT_TOO_OLD")
})

test_that("a Panel project opens", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  DBI::dbExecute(p$con, "INSERT INTO mapping VALUES ('{\"datasets\":{\"mode\":\"panel\",\"waves\":[]},\"fields\":[]}')")
  fz_close_project(p)
  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  expect_equal(fz_mapping(p)$datasets$mode, "panel")
})

test_that("a missing file is not found and nothing is created", {
  path <- tempfile(fileext = ".fuzzle")
  expect_fuzzle_error(fz_open_project(path), "PROJECT_NOT_FOUND")
  expect_false(file.exists(path))
})

test_that("a new project is titled after its file with no description", {
  p <- new_project("Census 2021")
  expect_equal(fz_project_about(p), list(title = "Census 2021", description = ""))
})

test_that("a saved title and description are there when the project opens again", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  about <- list(title = "Census 2021 linkage", description = "Links the census.\nFor the 2026 audit.")
  fz_save_project_about(p, about$title, about$description)
  fz_close_project(p)
  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  expect_equal(fz_project_about(p), about)
})

test_that("a blank title is refused and a title is kept without its outer spaces", {
  p <- new_project("people")
  expect_fuzzle_error(fz_save_project_about(p, "   "), "PROJECT_TITLE_BLANK")
  expect_equal(fz_project_about(p)$title, "people")
  fz_save_project_about(p, "  People  ", "  Kept as typed.  ")
  expect_equal(fz_project_about(p), list(title = "People", description = "  Kept as typed.  "))
})

test_that("a closed project refuses further calls", {
  p <- new_project()
  fz_close_project(p)
  expect_fuzzle_error(fz_datasets(p), "PROJECT_CLOSED")
})
