test_that("importing a CSV adds a dataset with the given name", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people")
  d <- fz_datasets(p)
  expect_equal(d$name, "people")
  expect_equal(d$kind, "csv")
  expect_equal(d$row_count, 3)
  expect_equal(d$columns[[1]], c("id", "given_name", "family_name", "dob"))
})

test_that("records are numbered from one in file order and kept as written text", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people")
  r <- fz_records(p, "people")
  expect_equal(r$record_id, 1:3)
  expect_equal(r$given_name, c("Ada", "Alan", "Grace"))
  expect_equal(r$id[1], "007")
  expect_equal(r$dob[1], "10/12/1815")
})

test_that("imported datasets survive reopening the project", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  fz_import_csv(p, fixture("people.csv"), "people")
  before <- fz_datasets(p)
  fz_close_project(p)
  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  expect_equal(fz_datasets(p), before)
  expect_equal(nrow(fz_records(p, 1)), 3)
})

test_that("a dataset records the source file path, size and hash", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people")
  d <- fz_datasets(p)
  expect_equal(d$source_path, fixture("people.csv"))
  expect_equal(d$source_size, 113)
  expect_equal(d$source_sha256, "ba0f7f4a9b7baa78478ccfc33735def3b625a527a05277692f83feee924d6488")
})

test_that("a new dataset is named after its file or the next free numbered name", {
  p <- new_project()
  expect_equal(fz_preview_csv(p, fixture("people.csv"))$name, list(name = "people", clashes_with = NULL))
  fz_import_csv(p, fixture("people.csv"))
  expect_equal(fz_preview_parquet(p, fixture("people.parquet"))$name,
    list(name = "people_2", clashes_with = "people"))
  # Names clash whatever their case.
  fz_import_parquet(p, fixture("people.parquet"), "People_2")
  expect_equal(fz_preview_csv(p, fixture("people.tsv"))$name$name, "people_3")
  fz_import_csv(p, fixture("people.tsv"))
  expect_equal(fz_datasets(p)$name, c("people", "People_2", "people_3"))
})

test_that("importing under a taken name is refused and adds nothing", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people")
  expect_fuzzle_error(fz_import_csv(p, fixture("people.tsv"), "PEOPLE"), "DATASET_NAME_TAKEN")
  expect_fuzzle_error(fz_import_parquet(p, fixture("people.parquet"), "people"), "DATASET_NAME_TAKEN")
  expect_equal(nrow(fz_datasets(p)), 1)
})

test_that("an import keeps only the chosen columns in file order", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people", columns = c("dob", "id"))
  expect_equal(fz_datasets(p)$columns[[1]], c("id", "dob"))
  expect_equal(unname(unlist(fz_records(p, "people", n = 1)[, -1])), c("007", "10/12/1815"))
  expect_equal(DBI::dbGetQuery(p$con, "SELECT columns FROM dataset_choices")$columns, '["id","dob"]')

  fz_import_parquet(p, fixture("people.parquet"), "pq", columns = c("dob", "given_name"))
  expect_equal(fz_datasets(p)$columns[[2]], c("given_name", "dob"))
  expect_equal(fz_records(p, "pq")$record_id, 1:3)

  expect_fuzzle_error(fz_import_csv(p, fixture("people.csv"), "x", columns = "nope"), "COLUMNS_MISSING")
})

test_that("records can be searched in any column or by record ID", {
  p <- new_project()
  fz_import_csv(p, text_file(c("id,name", "K,Ada Lovelace", "L,Alan Turing", "M,ada byron")), "people")
  names <- function(search) fz_records(p, "people", search)$name
  expect_equal(names("ADA"), c("Ada Lovelace", "ada byron"))
  expect_equal(names(" turing "), "Alan Turing")
  expect_equal(names("3"), "ada byron")
  expect_length(names(NULL), 3)
  expect_fuzzle_error(fz_records(p, "nope"), "DATASET_NOT_FOUND")
})

# --- CSV -------------------------------------------------------------------

test_that("preview detects the format and shows the first rows", {
  p <- new_project()
  preview <- fz_preview_csv(p, fixture("people.csv"))
  expect_equal(preview$format, list(delimiter = ",", hasHeader = TRUE, encoding = "utf-8"))
  expect_equal(names(preview$rows), c("id", "given_name", "family_name", "dob"))
  expect_equal(unname(unlist(preview$rows[1, ])), c("007", "Ada", "Lovelace", "10/12/1815"))
})

test_that("preview handles semicolons, quotes, embedded newlines and a byte order mark", {
  p <- new_project()
  preview <- fz_preview_csv(p, fixture("semicolon_quoted_bom.csv"))
  expect_equal(preview$format$delimiter, ";")
  expect_equal(names(preview$rows), c("id", "name", "note"))
  expect_equal(unname(unlist(preview$rows[1, ])), c("1", "Smith; John", "line one\nline two"))
  expect_equal(unname(unlist(preview$rows[2, ])), c("2", "Jane", "plain"))
})

test_that("a TSV file imports with tab detected", {
  p <- new_project()
  fz_import_csv(p, fixture("people.tsv"), "people")
  expect_equal(fz_datasets(p)$kind, "tsv")
  expect_equal(unname(unlist(fz_records(p, "people", n = 1)[, -1])), c("007", "Ada", "Lovelace"))
})

test_that("without a header columns are numbered and the first line is a record", {
  p <- new_project()
  fz_import_csv(p, fixture("no_header.csv"), "no_header", header = FALSE)
  d <- fz_datasets(p)
  expect_equal(d$columns[[1]], c("column_1", "column_2", "column_3"))
  expect_equal(d$row_count, 2)
  expect_equal(unname(unlist(fz_records(p, "no_header", n = 1)[, -1])), c("007", "Ada", "Lovelace"))
})

test_that("a Latin-1 file is detected and keeps accented letters", {
  p <- new_project()
  expect_equal(fz_preview_csv(p, fixture("latin1.csv"))$format$encoding, "latin-1")
  fz_import_csv(p, fixture("latin1.csv"), "latin1")
  expect_equal(fz_records(p, "latin1")[[3]][1:2], c("José", "Zoë"))
})

test_that("duplicate, empty and clashing header names are made unique", {
  p <- new_project()
  fz_import_csv(p, fixture("messy_header.csv"), "messy")
  expect_equal(fz_datasets(p)$columns[[1]], c("name", "name_2", "column_3", "dob"))
  fz_import_csv(p, text_file(c("ID,id,record_id", "7,8,9")), "clashes")
  expect_equal(fz_datasets(p)$columns[[2]], c("ID", "id_2", "record_id_2"))
  r <- fz_records(p, "clashes")
  expect_equal(r$record_id, 1)
  expect_equal(unname(unlist(r[1, -1])), c("7", "8", "9"))
})

# --- Parquet ---------------------------------------------------------------

test_that("Parquet imports numbered in file order, keeping its types", {
  p <- new_project()
  fz_import_parquet(p, fixture("people.parquet"), "people")
  fz_import_csv(p, fixture("people.csv"), "people_csv")
  r <- fz_records(p, "people")
  expect_equal(r$record_id, 1:3)
  expect_equal(names(r), c("record_id", "id", "given_name", "dob", "score"))
  expect_equal(r$given_name, c("Ada", "Alan", "Grace"))
  expect_true(is.na(r$score[2]))
  types <- DBI::dbGetQuery(p$con, "SELECT dataset_id, data_type FROM dataset_columns ORDER BY dataset_id, position")
  expect_equal(types$data_type[types$dataset_id == 1], c("INTEGER", "VARCHAR", "DATE", "DECIMAL(3,1)"))
  expect_equal(types$data_type[types$dataset_id == 2], rep("VARCHAR", 4))
  expect_equal(fz_datasets(p)$kind, c("parquet", "csv"))
})

test_that("an encrypted Parquet file reads only with its key, and a plain file ignores one", {
  key <- "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8="
  secret <- tempfile(fileext = ".parquet")
  p <- new_project()
  # Writing encrypted Parquet otherwise needs the httpfs download; reading does not.
  DBI::dbExecute(p$con, "SET force_mbedtls_unsafe = 'true'")
  DBI::dbExecute(p$con, sprintf("PRAGMA add_parquet_key('k', '%s')", key))
  DBI::dbExecute(p$con, sprintf("COPY (SELECT * FROM read_parquet('%s')) TO '%s'
    (FORMAT parquet, ENCRYPTION_CONFIG {footer_key: 'k'})", fixture("people.parquet"), secret))

  expect_fuzzle_error(fz_import_parquet(p, secret, "secret"), "PARQUET_KEY_NEEDED")
  fz_import_parquet(p, secret, "secret", key = key)
  fz_import_parquet(p, fixture("people.parquet"), "plain", key = key)
  origins <- DBI::dbGetQuery(p$con, "SELECT origin FROM dataset_origins ORDER BY dataset_id")$origin
  expect_equal(origins, c('{"kind":"parquet","encrypted":true}', '{"kind":"parquet","encrypted":false}'))
  expect_equal(nrow(fz_records(p, "secret")), 3)
})

test_that("a CSV origin is written as the app writes it", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "people")
  expect_equal(DBI::dbGetQuery(p$con, "SELECT origin FROM dataset_origins")$origin,
    '{"kind":"csv","format":{"delimiter":",","hasHeader":true,"encoding":"utf-8"}}')
})

test_that("a missing file is refused", {
  p <- new_project()
  expect_fuzzle_error(fz_import_csv(p, tempfile(fileext = ".csv"), "x"), "FILE_NOT_FOUND")
})
