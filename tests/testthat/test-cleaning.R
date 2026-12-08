# Cleans `values` as a Field of `type`, with its default steps or `cleaning`.
clean_values <- function(type, values, cleaning = fz_default_cleaning(type), parts = FALSE) {
  p <- new_project()
  fz_import_csv(p, text_file(c("value", paste0('"', values, '"'))), "values")
  fz_choose_datasets(p, "values")
  fz_save_mapping(p, fz_field("f", type, "value", cleaning = cleaning))
  rows <- fz_preview_cleaning(p, "f")$rows
  if (parts) rows[, -(1:2)] else rows$cleaned
}

test_that("cleaning matches the Fuzzle engine (golden fixture)", {
  golden <- function(name) fixture(file.path("golden", name))
  p <- new_project()
  fz_import_csv(p, golden("cleaning_inputs.csv"), "inputs")
  fz_choose_datasets(p, "inputs")
  fields <- lapply(jsonlite::fromJSON(golden("cleaning_fields.json"), simplifyVector = FALSE), function(f) {
    fz_field(f$name, f$fieldType, unlist(f$sourceA), unlist(f$sourceB),
      cleaning = if (is.null(f$cleaning)) fz_default_cleaning(f$fieldType) else f$cleaning)
  })
  fz_save_mapping(p, fields)
  # The Mapping is stored byte for byte as the app stores it.
  expected_mapping <- DBI::dbGetQuery(p$con, sprintf("SELECT mapping FROM read_csv('%s', all_varchar = true)",
    golden("cleaning_mapping.csv")))$mapping
  expect_equal(DBI::dbGetQuery(p$con, "SELECT mapping FROM mapping")$mapping, expected_mapping)

  fz_apply_cleaning(p)
  expected <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true) ORDER BY record_id::INT",
    golden("cleaning_expected.csv")))
  actual <- lapply(DBI::dbGetQuery(p$con, "SELECT * FROM ds_1_clean ORDER BY record_id"), as.character)
  expect_equal(names(actual), names(expected))
  for (column in names(expected)) expect_equal(actual[[column]], expected[[column]], label = column)
})

test_that("default steps blank placeholders and normalise text", {
  expect_equal(clean_values("id", c(" ab 12-34 ", "x/9.9", "N/A")), c("AB1234", "X99", NA))
  expect_equal(clean_values("phone", c("+44 (0)20 7946 0018", "0044 20 7946 0018", "020-7946-0018")),
    rep("02079460018", 3))
  expect_equal(clean_values("phone", c("+1 212 555 0100", "(212) 555-0100"),
    list(fz_step_phone_digits("1", ""))), rep("2125550100", 2))
  expect_equal(clean_values("email", c(" Ada.Lovelace@Example.ORG ", "o'brien+news@x.ie")),
    c("ada.lovelace@example.org", "o'brien+news@x.ie"))
  expect_equal(clean_values("postcode", c(" sw1a 1aa ", "90210-1234")), c("SW1A1AA", "902101234"))
  expect_equal(clean_values("categorical", c("  Female ", "M/F", "Não")), c("female", "m/f", "nao"))
  # A name that is only a suffix keeps it rather than becoming blank.
  expect_equal(clean_values("organisation_name",
    c("The Acme Trading Co. Ltd", "Smith & Sons Limited", "Bros of Intl Mfg Inc", "Ltd")),
    c("acme trading", "smith sons", "brothers international manufacturing", "ltd"))
})

test_that("dates in common formats are read day first, with their parts", {
  read <- clean_values("date", c("2023-12-31", "31/12/2023", "31-12-2023", "31 Dec 2023",
    "31 December 2023", "20231231", "05/03/2023", "1900-01-01"), parts = TRUE)
  expect_equal(read$cleaned, c(rep("2023-12-31", 6), "2023-03-05", NA))
  expect_equal(read$year[1:7], c(rep("2023", 7)))
  expect_equal(read$month[7], "03")
  expect_equal(read$day[7], "05")
  expect_equal(clean_values("date", "12/31/2023", list(fz_step_read_date(day_first = FALSE))), "2023-12-31")
  expect_equal(clean_values("date", c("05/03/47", "05/03/05", "31/31/2020")), c("1947-03-05", "2005-03-05", NA))
})

test_that("person names drop titles and suffixes and split into parts", {
  read <- clean_values("person_name",
    c("Lovelace, Ada King", "Dr. Alan Mathison Turing Jr", "Grace Hopper", "Cher"), parts = TRUE)
  expect_equal(read$cleaned, c("ada king lovelace", "alan mathison turing", "grace hopper", "cher"))
  expect_equal(read$given, c("ada", "alan", "grace", "cher"))
  expect_equal(read$middle, c("king", "mathison", NA, NA))
  expect_equal(read$family, c("lovelace", "turing", "hopper", NA))
})

test_that("addresses shorten street words and pick out house number and postcode", {
  read <- clean_values("address", c("Flat 3, 221B Baker Street, London NW1 6XE",
    "1600 Pennsylvania Avenue NW, Washington DC 20500", "Rose Cottage"), parts = TRUE)
  expect_equal(read$cleaned, c("flat 3 221b baker st london nw1 6xe",
    "1600 pennsylvania ave nw washington dc 20500", "rose cottage"))
  expect_equal(read$house_number, c("221b", "1600", NA))
  expect_equal(read$postcode, c("NW16XE", "20500", NA))
})

test_that("a step switched off is skipped", {
  expect_equal(clean_values("free_text", " Ada ", list(fz_step_trim(), fz_step_lowercase(enabled = FALSE))), "Ada")
})

test_that("a preview shows fifty records or only changed ones and counts them all", {
  p <- new_project()
  values <- c(rep("ada", 60), rep(" Ada ", 10), rep("N/A", 5))
  fz_import_csv(p, text_file(c("name", values)), "people")
  fz_choose_datasets(p, "people")
  fz_save_mapping(p, fz_field("name", "given_name", "name"))
  all <- fz_preview_cleaning(p, "name")
  expect_equal(nrow(all$rows), 50)
  expect_equal(all$changed, 15)
  expect_equal(all$blanked, 5)
  changed <- fz_preview_cleaning(p, "name", changed_only = TRUE)
  expect_equal(changed$rows$record_id[1], 61)
  expect_equal(nrow(changed$rows), 15)
})

test_that("a linked preview cleans either side and joins source columns", {
  p <- new_project()
  fz_import_csv(p, fixture("people.csv"), "a")
  fz_import_csv(p, fixture("people.tsv"), "b")
  fz_choose_datasets(p, "a", "b")
  fz_save_mapping(p, fz_field("name", "person_name", a = c("given_name", "family_name"), b = "family_name"))
  expect_equal(fz_preview_cleaning(p, "name", "a")$rows$raw[1], "Ada Lovelace")
  expect_equal(fz_preview_cleaning(p, "name", "b")$rows$cleaned[1], "lovelace")
  expect_fuzzle_error(fz_preview_cleaning(p, "nope"), "FIELD_NOT_FOUND")
})

test_that("applying cleaning stores each field's values, and its status follows the mapping", {
  path <- tempfile(fileext = ".fuzzle")
  p <- fz_create_project(path)
  fz_import_csv(p, fixture("people.csv"), "a")
  fz_import_csv(p, fixture("people.tsv"), "b")
  fz_choose_datasets(p, "a", "b")
  fz_save_mapping(p, list(
    fz_field("name", "person_name", a = c("given_name", "family_name"), b = c("given_name", "family_name")),
    fz_field("id", "id", a = "id", b = "id")
  ))
  expect_equal(fz_cleaning_status(p), "not_applied")
  expect_fuzzle_error(fz_cleaned_records(p), "CLEANING_NOT_APPLIED")
  fz_apply_cleaning(p)
  expect_equal(fz_cleaning_status(p), "up_to_date")
  a <- fz_cleaned_records(p, "a")
  expect_equal(names(a), c("record_id", "name", "name__given", "name__middle", "name__family", "id"))
  expect_equal(a$name[1], "ada lovelace")
  expect_equal(fz_cleaned_records(p, "b")$id, c("007", "012"))
  expect_equal(DBI::dbGetQuery(p$con, "SELECT count(*) AS n FROM run_stages WHERE kind = 'cleaning'")$n, 2)
  fz_close_project(p)

  p <- fz_open_project(path)
  on.exit(fz_close_project(p))
  expect_equal(fz_cleaning_status(p), "up_to_date")
  fz_save_mapping(p, list(
    fz_field("name", "person_name", a = c("given_name", "family_name"), b = c("given_name", "family_name")),
    fz_field("id", "id", a = "id", b = "id", cleaning = list(fz_step_trim())),
    fz_field("new", "free_text", a = "id", b = "id")
  ))
  expect_equal(fz_cleaning_status(p), "out_of_date")
  expect_equal(fz_field_cleaning(p),
    data.frame(field = c("name", "id", "new"), status = c("up_to_date", "out_of_date", "not_applied")))
})

test_that("removing accents also folds letters that are not a base letter with an accent", {
  expect_equal(clean_values("free_text", "ß æ Æ œ ø ł đ ð ı þ é",
    list(fz_step_remove_accents())), "ss ae AE oe o l d d i th e")
})
