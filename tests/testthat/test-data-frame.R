test_that("a data frame imports as a Dataset with its types and row order", {
  p <- new_project()
  data <- data.frame(id = c(3L, 1L), name = c("Ada", NA), born = as.Date(c("1815-12-10", NA)),
    kind = factor(c("x", "y")), stringsAsFactors = FALSE)
  fz_import_data_frame(p, data, "people")
  records <- fz_records(p, "people")
  expect_equal(records$record_id, c(1, 2))
  data$kind <- as.character(data$kind)
  expect_equal(records[c("id", "name", "born", "kind")], data, ignore_attr = TRUE)
  expect_equal(fz_datasets(p)$kind, "parquet")
  fz_import_data_frame(p, data, "ids", columns = "id")
  expect_equal(names(fz_records(p, "ids")), c("record_id", "id"))
  expect_fuzzle_error(fz_import_data_frame(p, data, "People"), "DATASET_NAME_TAKEN")
  expect_fuzzle_error(fz_import_data_frame(p, list(a = 1), "x"), "NOT_A_DATA_FRAME")
  expect_fuzzle_error(fz_import_data_frame(p, data, ""), "INVALID_NAME")
  # The data frame is no longer registered after import.
  expect_false("fuzzler_import_data" %in% DBI::dbListTables(p$con))
})
