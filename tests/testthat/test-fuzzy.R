for (link in c(FALSE, TRUE)) {
  name <- if (link) "fuzzy_link" else "fuzzy_dedupe"
  test_that(paste("fuzzy matching matches the Fuzzle engine:", name), {
    p <- fuzzy_project(link)
    file <- function(table) paste0(name, "_", table, ".csv")
    # The settings are stored byte for byte as the app stores them.
    expect_golden(p, "SELECT settings FROM fuzzy_settings", file("settings"))
    fz_run_matching(p)
    # Scores are read back through text, as the CSV holds them.
    expect_golden(p, "SELECT * EXCLUDE (rules, levels, blocks, score),
        round(score, 6)::VARCHAR AS score, array_to_string(rules, '|') AS rules,
        array_to_string(levels, '|') AS levels, array_to_string(blocks, '|') AS blocks
      FROM match_pairs ORDER BY a, b", file("pairs"))
    expect_golden(p, "SELECT * FROM group_members ORDER BY side, record_id", file("groups"))
    expect_golden(p, "SELECT * FROM score_histogram ORDER BY bin", file("histogram"))
    expect_golden(p, "SELECT * FROM pair_bands ORDER BY ALL", file("pair_bands"))
    run <- DBI::dbGetQuery(p$con, sprintf("SELECT * FROM read_csv('%s', all_varchar = true)", golden(file("run"))))
    expected_summary <- jsonlite::fromJSON(run$summary, simplifyVector = FALSE)
    expected_summary$runTimeMs <- NULL
    summary <- fz_matching_summary(p)
    summary$runTimeMs <- NULL
    expect_equal(summary, expected_summary)
    expect_equal(DBI::dbGetQuery(p$con, "SELECT inputs FROM matching_run")$inputs, run$inputs)
  })
}
