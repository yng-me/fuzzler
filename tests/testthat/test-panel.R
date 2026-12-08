# The Panel runs the engine made on the fuzzy fixtures and a third Wave
# (`panel_*` fixtures), made again in R: a Link project turned into a Panel,
# a third Wave added with Panel ID columns, run; then, for the weighted run,
# a Verdict splitting a member and a second run.

panel_project <- function(exact_only, settings = "fuzzy_settings.json", env = parent.frame()) {
  p <- fuzzy_project(TRUE, settings, env = env)
  if (exact_only) DBI::dbExecute(p$con, "DELETE FROM fuzzy_settings")
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", as.Date("2023-01-01"), panel_id_column = "pid")
  fz_choose_waves(p, waves)
  fz_apply_cleaning(p)
  fz_run_matching(p)
  p
}

expect_panel_run <- function(p, name) {
  file <- function(table) paste0(name, "_", table, ".csv")
  expect_golden(p, "SELECT dataset_a, dataset_b, a, b, array_to_string(rules, '|') AS rules, round(score, 9)::VARCHAR AS score,
      array_to_string(levels, '|') AS levels, vetoed, band, array_to_string(blocks, '|') AS blocks, linked, lost_one_to_one
    FROM match_pairs ORDER BY ALL", file("pairs"))
  expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
  expect_golden(p, "SELECT group_id, size, a_records, b_records, array_to_string(rules, '|') AS rules,
      round(lowest_score, 6)::VARCHAR AS lowest_score FROM group_summary ORDER BY group_id", file("group_summary"))
  expect_golden(p, "SELECT * FROM panel_ids ORDER BY dataset, record_id", file("panel_ids"))
  expect_golden(p, "SELECT * EXCLUDE (changed_at) FROM panel_id_changes ORDER BY seq", file("panel_id_changes"))
  expect_golden(p, "SELECT * FROM panel_id_next", file("panel_id_next"))
  expect_golden(p, "SELECT * FROM score_histogram ORDER BY ALL", file("histogram"))
  # The links kept for the next run, named as the engine names them.
  expect_golden(p, "SELECT l.link, (SELECT count(*) FROM panel_link_pairs p WHERE p.link = l.link) AS pairs,
      (SELECT sum(n) FROM panel_link_counts c WHERE c.link = l.link) AS counted FROM panel_links l ORDER BY ALL", file("links"))
  run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
  expected <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
  summary <- fz_matching_summary(p)
  expected$runTimeMs <- summary$runTimeMs <- NULL
  expect_equal(summary, expected)
}

test_that("a Panel's Mapping is the engine's", {
  p <- fuzzy_project(TRUE)
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", "2023-01-01", panel_id_column = "pid")
  fz_choose_waves(p, waves)
  expect_identical(query_value(p$con, "SELECT mapping FROM mapping"), readLines(golden("panel_mapping.json"), warn = FALSE))
  expect_equal(fz_cleaning_status(p), "out_of_date")
})

test_that("a weighted Panel run matches the Fuzzle engine, then keeps its Panel IDs", {
  p <- panel_project(FALSE)
  expect_panel_run(p, "panel_weighted_run1")
  expect_equal(nrow(fz_panel_ids(p)), 27)
  # John Smith of Wave 2 and Wave 3 judged apart, then run again.
  DBI::dbExecute(p$con, "INSERT INTO verdicts VALUES (2, 3, 5, 3, 'unmatched', '2026-01-01T00:00:00Z', NULL)")
  fz_run_matching(p)
  expect_panel_run(p, "panel_weighted_run2")
  expect_equal(fz_panel_id_changes(p)$reason, c("broughtInClash", "split"))
})

test_that("a probabilistic Panel run trains one Model on every Wave link, as the Fuzzle engine does", {
  p <- panel_project(FALSE, "probabilistic_settings.json")
  expected <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden("panel_prob_model.csv")))
  saved <- DBI::dbGetQuery(p$con, "SELECT inputs, model FROM trained_model")
  expect_identical(saved$inputs, expected$inputs)
  expect_identical(saved$model, expected$model)
  # The engine's fixtures are of a second run, which keeps the Model.
  fz_run_matching(p)
  expect_panel_run(p, "panel_prob")
  expect_identical(DBI::dbGetQuery(p$con, "SELECT inputs, model FROM trained_model"), saved)
  # Training again finds the same Model.
  DBI::dbExecute(p$con, "DELETE FROM trained_model")
  expect_identical(model_json(fz_train_model(p)), expected$model)
})

test_that("an Exact-rules-only Panel run matches the Fuzzle engine", {
  expect_panel_run(panel_project(TRUE), "panel_exact_run1")
})

test_that("Panels refuse what the engine refuses", {
  p <- fuzzy_project(TRUE)
  fz_import_csv(p, golden("panel_c.csv"), "c")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"))), "TOO_FEW_WAVES")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2020-01-01"))), "WAVE_DATE_TAKEN")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("a", "2021-01-01"))), "DATASET_IN_TWO_WAVES")
  expect_fuzzle_error(fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2021-01-01", panel_id_column = "nope"))), "COLUMN_NOT_FOUND")
  fz_choose_waves(p, list(fz_wave("a", "2020-01-01"), fz_wave("c", "2021-01-01")))
  expect_fuzzle_error(fz_convert_to_panel(p, "2020-01-01", "2021-01-01"), "NOT_A_LINK")
  fz_apply_cleaning(p)
  fz_run_matching(p)
  expect_fuzzle_error(fz_choose_datasets(p, "a"), "PANEL_CANNOT_GO_BACK")
  expect_fuzzle_error(fz_set_verdicts(p, 1, 1, "matched"), "INVALID_PAIRS")
})

# The engine's review session on the weighted Panel (`panel_review_*`):
# Verdicts across Waves, undo, then groups updated; then thresholds moved.
expected_review <- jsonlite::fromJSON(golden("panel_review.json"), simplifyVector = FALSE)

for (stop in c("update", "thresholds")) {
  test_that(paste("Panel review matches the Fuzzle engine:", stop), {
    p <- panel_project(FALSE)
    counts <- c(
      fz_set_verdicts(p, c(3, 7), c(3, 5), "matched", 1, 2),
      fz_set_verdicts(p, c(5, 3), c(2, 3), "unmatched", c(2, 1), c(3, 2)),
      fz_set_verdicts(p, 5, 1, "uncertain", "a", "c"),
      fz_undo(p) * 0,
      fz_undo(p, 2))
    status <- fz_review_status(p)
    details <- list(fz_pair_details(p, 5, 1, 1, 3), fz_pair_details(p, 9, 5, 2, 3))
    fz_update_groups(p)
    name <- paste0("panel_review_", stop)
    if (stop == "thresholds") {
      fz_apply_thresholds(p, 85, 60)
      expect_equal(fz_band_counts(p, 90, 70), expected_review$bandCounts[c("matched", "review", "nonMatch")])
    } else {
      expect_equal(counts, unlist(expected_review$counts))
      camel <- function(x) setNames(x, c("toReview", "uncertain", "matched", "unmatched", "pending"))
      expect_equal(camel(status)[names(expected_review$status)], expected_review$status, ignore_attr = TRUE)
      expect_equal(camel(fz_review_status(p))[names(expected_review$afterUpdate)], expected_review$afterUpdate, ignore_attr = TRUE)
      expect_equal(nrow(fz_review_pairs(p)), 1)
      expect_equal(names(fz_decisions(p))[2:3], c("dataset_a", "dataset_b"))
      for (i in 1:2) {
        e <- expected_review$details[[i]]
        expect_equal(details[[i]]$score, e$score, tolerance = 1e-12)
        expect_equal(details[[i]]$across_gap, e$acrossGap)
        expect_equal(details[[i]]$fields$level, vapply(e$comparisons, `[[`, "", "level"))
        expect_equal(details[[i]]$fields$points, vapply(e$comparisons, `[[`, 0, "points"), tolerance = 1e-12)
        expect_equal(details[[i]]$verdict, e$verdict %||% NA_character_)
      }
    }
    file <- function(table) paste0(name, "_", table, ".csv")
    expect_golden(p, "SELECT * EXCLUDE (decided_at) FROM decisions ORDER BY seq", file("decisions"))
    expect_golden(p, "SELECT * EXCLUDE (decided_at) FROM verdicts ORDER BY ALL", file("verdicts"))
    expect_golden(p, "SELECT dataset_a, dataset_b, a, b, band, linked, lost_one_to_one FROM match_pairs ORDER BY ALL", file("pairs"))
    expect_golden(p, "SELECT dataset_a, dataset_b, a, b FROM review_pairs ORDER BY ALL", file("review_pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT group_id, size, a_records, b_records, array_to_string(rules, '|') AS rules,
        round(lowest_score, 6)::VARCHAR AS lowest_score FROM group_summary ORDER BY group_id", file("group_summary"))
    expect_golden(p, "SELECT * FROM panel_ids ORDER BY dataset, record_id", file("panel_ids"))
    expect_golden(p, "SELECT * EXCLUDE (changed_at) FROM panel_id_changes ORDER BY seq", file("panel_id_changes"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expected <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    expected$panelLinks <- lapply(expected$panelLinks, function(l) modifyList(l, list(kept = FALSE)))
    summary <- fz_matching_summary(p)
    expected$runTimeMs <- summary$runTimeMs <- NULL
    expect_equal(summary, expected)
  })
}

# The engine's export of the weighted Panel after a few Verdicts (`export_panel`).
test_that("Panel export matches the Fuzzle engine", {
  p <- panel_project(FALSE)
  fz_set_verdicts(p, 3, 3, "matched", "a", "b")
  fz_set_verdicts(p, 5, 2, "uncertain", "b", "c")
  fz_set_verdicts(p, 5, 3, "unmatched", "b", "c")
  fz_update_groups(p)
  folder <- tempfile()
  dir.create(folder)
  tables <- c("summary", "long", "wide", "pairs", "decisions", "id_changes", "household_events")
  expect_length(fz_export(p, folder, tables), 14)
  exported <- function(path) gsub("\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ", "<time>", readLines(path))
  manifest <- function(path) {
    m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    m[setdiff(names(m), c("fuzzleVersion", "exportedAt", "inputs"))]
  }
  for (table in tables) {
    expected <- golden(file.path("export_panel", paste0(table, ".csv")))
    # Wide's order is open between rows of one member: two Records in one Wave.
    rows <- function(path) if (table == "wide") sort(exported(path), method = "radix") else exported(path)
    expect_equal(rows(file.path(folder, paste0(table, ".csv"))), rows(expected), label = table)
    expect_equal(manifest(file.path(folder, paste0(table, ".manifest.json"))),
      manifest(golden(file.path("export_panel", paste0(table, ".manifest.json")))), label = paste(table, "manifest"))
  }
})

# The engine's Labels and Evaluation on the weighted Panel (`evaluation_panel.json`).
test_that("Panel Labels and Evaluation match the Fuzzle engine", {
  expected <- jsonlite::fromJSON(golden("evaluation_panel.json"), simplifyVector = FALSE)
  p <- panel_project(FALSE)
  imported <- fz_import_labels(p, golden("labels_panel.csv"))
  expect_equal(imported, list(labels = expected$imported$labels,
    records_not_found = expected$imported$recordsNotFound, invalid_rows = expected$imported$invalidRows))
  fz_set_verdicts(p, 5, 3, "unmatched", 2, 3)
  fz_set_verdicts(p, 3, 3, "matched", 1, 2)
  expect_equal(fz_evaluate(p, 80, 50), engine_evaluation(expected$atRun, TRUE), ignore_attr = TRUE)
  expect_equal(fz_evaluate(p, 60, 30), engine_evaluation(expected$at60_30, TRUE), ignore_attr = TRUE)
  expect_fuzzle_error(fz_import_labels(p, golden("labels_link.csv")), "LABELS_INVALID")
})

test_that("a Panel previews and returns each Wave's cleaned values", {
  p <- panel_project(TRUE)
  preview <- fz_preview_cleaning(p, "name", "c", n = 2)
  expect_equal(preview$rows$raw[1:2], c("Mary Jackson", "Jon Smyth"))
  expect_equal(nrow(fz_preview_cleaning(p, "name", 2)$rows), 9)
  records <- fz_cleaned_records(p, "c")
  expect_equal(nrow(records), 7)
  expect_identical(records, DBI::dbGetQuery(p$con, "SELECT * FROM ds_3_clean ORDER BY record_id"))
  expect_fuzzle_error(fz_cleaned_records(p, "nope"), "DATASET_NOT_FOUND")
  fz_import_csv(p, golden("panel_c.csv"), "d")
  expect_fuzzle_error(fz_preview_cleaning(p, "name", "d"), "DATASET_NOT_FOUND")
})

test_that("Households are followed across Waves as the Fuzzle engine follows them", {
  p <- fuzzy_project(TRUE)
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  household <- function(waves, b_column) lapply(waves, function(w) {
    w$householdColumn <- if (w$dataset == 2) b_column else "district"
    w
  })
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", "2023-01-01", panel_id_column = "pid")
  fz_choose_waves(p, household(waves, "dist"))
  fz_apply_cleaning(p)
  expect_equal(fz_wave_households(p),
    data.frame(dataset = c(1, 2, 3), households = c(6, 6, 4), records = c(11, 9, 7), alone = c(3, 4, 2)))
  fz_run_matching(p)
  expect_households <- function(run) {
    file <- function(table) sprintf("panel_households_run%d_%s.csv", run, table)
    expect_golden(p, "SELECT * FROM household_ids ORDER BY dataset, record_id", file("ids"))
    expect_golden(p, "SELECT * FROM household_events ORDER BY seq", file("events"))
    expect_golden(p, "SELECT * FROM household_id_next", file("next"))
    expect_golden(p, "SELECT * FROM panel_ids ORDER BY dataset, record_id", file("panel_ids"))
  }
  expect_households(1)
  # Choosing another Household column needs no Cleaning; Records keep the IDs they had.
  fz_choose_waves(p, household(fz_mapping(p)$datasets$waves, "wd"))
  expect_identical(query_value(p$con, "SELECT mapping FROM mapping"), readLines(golden("panel_households_mapping.json"), warn = FALSE))
  expect_equal(fz_cleaning_status(p), "up_to_date")
  fz_run_matching(p)
  expect_households(2)
  expect_equal(fz_household_events(p)$kind[8:9], c("split", "ended"))
  expect_equal(nrow(fz_household_ids(p)), 27)
  # New thresholds link them again from the same Panel IDs.
  fz_apply_thresholds(p, 90, 50)
  expect_equal(nrow(fz_household_ids(p)), 27)
})

# The engine's export of the Household run (`export_panel_households`).
test_that("a Panel's Households export as the Fuzzle engine exports them", {
  p <- fuzzy_project(TRUE)
  fz_convert_to_panel(p, "2020-01-01", "2021-07-01")
  fz_import_csv(p, golden("panel_c.csv"), "c")
  waves <- fz_mapping(p)$datasets$waves
  waves[[1]]$panelIdColumn <- "id"
  waves[[3]] <- fz_wave("c", "2023-01-01", panel_id_column = "pid")
  fz_choose_waves(p, lapply(waves, function(w) modifyList(w, list(householdColumn = if (w$dataset == 2) "dist" else "district"))))
  fz_apply_cleaning(p)
  fz_run_matching(p)
  folder <- tempfile()
  dir.create(folder)
  tables <- c("long", "wide", "household_events")
  fz_export(p, folder, tables)
  manifest <- function(path) {
    m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    m[setdiff(names(m), c("fuzzleVersion", "exportedAt", "inputs"))]
  }
  for (table in tables) {
    expected <- golden(file.path("export_panel_households", paste0(table, ".csv")))
    rows <- function(path) if (table == "wide") sort(readLines(path), method = "radix") else readLines(path)
    expect_equal(rows(file.path(folder, paste0(table, ".csv"))), rows(expected), label = table)
    expect_equal(manifest(file.path(folder, paste0(table, ".manifest.json"))),
      manifest(golden(file.path("export_panel_households", paste0(table, ".manifest.json")))), label = paste(table, "manifest"))
  }
})
