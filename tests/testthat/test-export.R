LINK_TABLES <- c("summary", "long", "wide", "pairs", "decisions")

# The exports the engine wrote from the fuzzy fixtures, with a Source ID on
# Dataset a and some Verdicts (`export_*` fixture folders), made again in R.

# Text of an exported file with its timestamps masked.
exported <- function(path) gsub("\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ", "<time>", readLines(path))

for (link in c(FALSE, TRUE)) {
  name <- if (link) "export_link" else "export_dedupe"
  test_that(paste("export matches the Fuzzle engine:", name), {
    p <- fuzzy_project(link)
    fz_set_source_id(p, "a", "id")
    fz_run_matching(p)
    if (link) {
      fz_set_verdicts(p, 3, 3, "matched")
      fz_set_verdicts(p, 7, 5, "uncertain")
    } else {
      fz_set_verdicts(p, 6, 7, "uncertain")
    }
    folder <- tempfile()
    dir.create(folder)
    written <- fz_export(p, folder, LINK_TABLES)
    expect_length(written, 10)
    for (table in LINK_TABLES) {
      expected <- golden(file.path(name, paste0(table, ".csv")))
      expect_equal(exported(file.path(folder, paste0(table, ".csv"))), exported(expected), label = table)
      manifest <- function(path) {
        m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
        m[setdiff(names(m), c("fuzzleVersion", "exportedAt", "inputs"))]
      }
      expect_equal(manifest(file.path(folder, paste0(table, ".manifest.json"))),
        manifest(golden(file.path(name, paste0(table, ".manifest.json")))), label = paste(table, "manifest"))
    }
    expect_equal(fz_results(p, "summary"), utils::read.csv(golden(file.path(name, "summary.csv"))), ignore_attr = TRUE)
  })
}

test_that("export refuses to overwrite, and protects formulas when asked", {
  p <- fuzzy_project(FALSE)
  fz_run_matching(p)
  folder <- tempfile()
  dir.create(folder)
  fz_export(p, folder, "decisions")
  expect_fuzzle_error(fz_export(p, folder, "decisions"), "EXPORT_FILES_EXIST")
  expect_fuzzle_error(fz_export(p, folder, character()), "NOTHING_TO_EXPORT")
  expect_fuzzle_error(fz_results(p, "id_changes"), "ID_CHANGES_NEED_A_PANEL")
  expect_fuzzle_error(fz_export(p, folder, "household_events"), "HOUSEHOLD_EVENTS_NEED_A_PANEL")
  DBI::dbExecute(p$con, "UPDATE ds_1_raw SET id = '=HYPERLINK(1)' WHERE record_id = 1")
  fz_export(p, folder, "long", replace = TRUE, protect_formulas = TRUE)
  expect_match(readLines(file.path(folder, "long.csv"))[2], "'=HYPERLINK(1)", fixed = TRUE)
  fz_export(p, folder, "long", format = "parquet", replace = TRUE)
  expect_equal(nrow(DBI::dbGetQuery(p$con, sprintf("SELECT * FROM '%s'", file.path(folder, "long.parquet")))), 11)
})
