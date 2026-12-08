# Codes the rphonetic crate (4.0.0) gives, as the engine's Double Metaphone keys.
test_that("Double Metaphone codes match rphonetic", {
  words <- c("Smith", "Schmidt", "Thompson", "Michael", "Caesar", "laugh", "Arnow",
    "Filipowicz", "Wasserman", "Jose", "ichthyophagi", "dier", "ADIER", "peña", " ", NA)
  expect_equal(double_metaphone(words), c("SM0", "XMT", "TMPS", "MKL", "SSR", "LF", "ARN",
    "FLPT", "ASRM", "HS", "AX0F", "TR", "AT", "PN", NA, NA))
})

test_that("a Double Metaphone Blocking rule finds Candidate pairs", {
  p <- new_project()
  fz_import_csv(p, text_file(c("id,name", "1,John Smith", "2,Jon Smyth", "3,Ann Jones")), "people")
  fz_choose_datasets(p, "people")
  fz_save_mapping(p, list(fz_field("name", "person_name", a = "name")))
  fz_save_exact_rules(p, list())
  fz_save_fuzzy_settings(p, fz_blocking_rule("family sound", fz_key("name", "family", "double_metaphone")),
    keep_from = 0)
  fz_apply_cleaning(p)
  # Twice: the second run finds the codes table and macro left by the first.
  for (run in 1:2) {
    fz_run_matching(p)
    pairs <- DBI::dbGetQuery(p$con, "SELECT a, b, array_to_string(blocks, '|') AS blocks FROM match_pairs")
    expect_equal(pairs, data.frame(a = 1, b = 2, blocks = "family sound"), ignore_attr = TRUE)
  }
})
