# The Mapping: which Datasets take part in matching, and the Fields compared
# (as the engine's mapping.rs). Settings are kept in the app's JSON shape:
# named lists are objects and unnamed lists are arrays.

FIELD_TYPES <- c(
  "personName", "givenName", "familyName", "organisationName", "date", "address",
  "postcode", "coordinates", "areaCode", "age", "id", "phone", "email", "freeText",
  "categorical"
)

#' Define a Field
#'
#' A Field is a named variable used for matching, such as date of birth, with
#' a Field type that decides its default Cleaning and comparison. Each
#' Dataset supplies at most one source for it: one column, or several joined
#' in order with a space.
#'
#' @param name The Field's name, unique in the Mapping ignoring case.
#' @param type The Field type: one of `"person_name"`, `"given_name"`,
#'   `"family_name"`, `"organisation_name"`, `"date"`, `"address"`,
#'   `"postcode"`, `"coordinates"`, `"area_code"`, `"age"`, `"id"`, `"phone"`,
#'   `"email"`, `"free_text"` or `"categorical"` (or the app's camelCase).
#' @param a Columns of Dataset A (the deduplicated Dataset) that make it.
#' @param b Columns of Dataset B that make it; empty when deduplicating.
#' @param cleaning A list of Cleaning steps, run in order; by default the
#'   type's own (see [fz_default_cleaning()]).
#' @return A `fuzzle_field`.
#' @export
#' @examples
#' fz_field("dob", "date", a = "birth_date", b = "dob")
#' fz_field("name", "person_name", a = c("given", "family"),
#'   cleaning = list(fz_step_trim(), fz_step_lowercase()))
fz_field <- function(name, type, a = character(), b = character(),
                     cleaning = fz_default_cleaning(type)) {
  type <- field_type(type)
  structure(list(
    name = name,
    fieldType = type,
    sourceA = as.list(as.character(a)),
    sourceB = as.list(as.character(b)),
    cleaning = unclass_steps(cleaning)
  ), class = "fuzzle_field")
}

#' @export
print.fuzzle_field <- function(x, ...) {
  cat(sprintf("<fuzzle field> %s (%s)\n", x$name, x$fieldType))
  cat("  A:", if (length(x$sourceA)) paste(unlist(x$sourceA), collapse = " + ") else "-", "\n")
  cat("  B:", if (length(x$sourceB)) paste(unlist(x$sourceB), collapse = " + ") else "-", "\n")
  steps <- vapply(x$cleaning, function(s) paste0(s$step, if (!isTRUE(s$enabled)) " (off)" else ""), "")
  cat("  cleaning:", if (length(steps)) paste(steps, collapse = ", ") else "none", "\n")
  invisible(x)
}

#' Choose the Datasets to match, and the Mapping
#'
#' `fz_choose_datasets()` points the Mapping at one Dataset to deduplicate,
#' or two to link. Fields keep their names, types and Cleaning; a Field's
#' source is cleared unless the new Dataset has all of its columns.
#' `fz_save_mapping()` replaces the Mapping's Fields; Exact rules lose terms
#' whose Field has gone. `fz_mapping()` returns the saved Mapping.
#'
#' @inheritParams fz_close_project
#' @param a The Dataset to deduplicate, or Dataset A to link, by name or ID.
#' @param b Dataset B to link, by name or ID; `NULL` to deduplicate `a`.
#' @param fields A list of Fields from [fz_field()].
#' @return `fz_mapping()`: a list with `datasets` (its `mode`, and the
#'   Dataset IDs) and `fields`, or `NULL` before any is saved. The others: `p`,
#'   invisibly.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @examples
#' fz_mapping(p)$datasets
#' fz_close_project(p)
fz_choose_datasets <- function(p, a, b = NULL) {
  check_project(p)
  datasets <- if (is.null(b)) {
    list(mode = "dedupe", dataset = dataset_id(p, a))
  } else {
    list(mode = "link", a = dataset_id(p, a), b = dataset_id(p, b))
  }
  ids <- mapping_ids(datasets)
  columns_a <- column_names(p, ids[1])
  columns_b <- if (length(ids) > 1) column_names(p, ids[2])
  fields <- lapply(fz_mapping(p)$fields, function(f) {
    if (!all(unlist(f$sourceA) %in% columns_a)) f$sourceA <- list()
    if (is.null(columns_b) || !all(unlist(f$sourceB) %in% columns_b)) f$sourceB <- list()
    f
  })
  store_mapping(p, list(datasets = datasets, fields = fields))
}

#' @rdname fz_choose_datasets
#' @export
fz_save_mapping <- function(p, fields) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) {
    fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  }
  if (inherits(fields, "fuzzle_field")) fields <- list(fields)
  store_mapping(p, list(datasets = mapping$datasets, fields = lapply(fields, unclass)))
}

#' @rdname fz_choose_datasets
#' @export
fz_mapping <- function(p) {
  check_project(p)
  json <- query_value(p$con, "SELECT mapping FROM mapping")
  if (is.na(json)) return(NULL)
  mapping <- from_json(json)
  mapping$fields <- lapply(mapping$fields, structure, class = "fuzzle_field")
  mapping
}

#' Panels: follow the same people through Waves
#'
#' A Panel links two or more Datasets, its Waves, each collected on a
#' reference date: each Wave is linked one-to-one with the one before, then
#' Records still unlinked are tried against earlier Waves, nearest first.
#' Every Panel member gets a Panel ID that later runs keep.
#'
#' `fz_wave()` describes one Wave. `fz_choose_waves()` makes the Mapping a
#' Panel of `waves`. `fz_convert_to_panel()` makes a Link project a Panel of
#' its two Datasets, each side's columns becoming its Wave's; Verdicts,
#' Decisions and Labels are kept, turned round when B is the earlier Wave.
#' Once a Panel has run there is no going back to deduplicating or linking.
#'
#' @inheritParams fz_close_project
#' @param dataset The Wave's Dataset, by name or ID.
#' @param date Its reference date, as a `Date` or `"YYYY-MM-DD"`.
#' @param sources The columns it gives each Field, as a named list of
#'   character vectors; a Field it leaves out takes the Field's own columns
#'   (`a` in [fz_field()]) when the Dataset has them all.
#' @param panel_id_column A column of Panel IDs from an earlier system, to
#'   keep; `NULL` for none.
#' @param household_column A column whose shared values group the Wave's
#'   Records into Households (see [fz_household_ids()]); `NULL` for none.
#' @param waves A list of Waves from `fz_wave()`.
#' @param date_a,date_b The reference dates of Datasets A and B.
#' @return `fz_wave()`: a list. The others: `p`, invisibly.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @examples
#' fz_wave("clinic", "2024-01-01", panel_id_column = "patient_id")
#'
#' fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
#' waves <- fz_mapping(p)$datasets$waves
#' waves[[1]]$panelIdColumn <- "patient_id"
#' fz_choose_waves(p, waves)
#' fz_close_project(p)
fz_wave <- function(dataset, date, sources = list(), panel_id_column = NULL, household_column = NULL) {
  wave <- list(dataset = dataset, referenceDate = format(as.Date(date), "%Y-%m-%d"),
    sources = lapply(sources, function(s) as.list(as.character(s))), panelIdColumn = panel_id_column)
  wave$householdColumn <- household_column
  wave
}

#' @rdname fz_wave
#' @export
fz_choose_waves <- function(p, waves) {
  check_project(p)
  waves <- lapply(waves, function(w) {
    w$dataset <- dataset_id(p, w$dataset)
    w
  })
  fields <- lapply(fz_mapping(p)$fields, unclass)
  store_mapping(p, list(datasets = list(mode = "panel", waves = waves), fields = fields))
}

#' @rdname fz_wave
#' @export
fz_convert_to_panel <- function(p, date_a, date_b) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (!identical(mapping$datasets$mode, "link")) fz_abort("NOT_A_LINK", "Only a Link project can become a Panel.")
  a <- mapping$datasets$a
  b <- mapping$datasets$b
  fields <- lapply(mapping$fields, unclass)
  wave <- function(dataset, date, side) {
    sources <- Filter(length, lapply(fields, `[[`, side))
    names(sources) <- vapply(Filter(function(f) length(f[[side]]) > 0, fields), `[[`, "", "name")
    fz_wave(dataset, date, sources)
  }
  waves <- list(wave(a, date_a, "sourceA"), wave(b, date_b, "sourceB"))
  # A Panel's pairs run from the earlier Wave to the later.
  turn_round <- if (as.Date(date_b) < as.Date(date_a)) unlist(lapply(c("verdicts", "decisions", "labels"), function(table) c(
    sprintf("CREATE OR REPLACE TEMP TABLE turned AS
       SELECT * REPLACE (%s AS dataset_a, %s AS dataset_b, b AS a, a AS b)
       FROM %s WHERE dataset_a = %s AND dataset_b = %s", b, a, table, a, b),
    sprintf("DELETE FROM %s WHERE dataset_a = %s AND dataset_b = %s", table, a, b),
    sprintf("INSERT INTO %s SELECT * FROM turned", table),
    "DROP TABLE turned")))
  for (f in fields) for (step in f$cleaning) check_step(p, step)
  write_mapping(p, list(datasets = panel_datasets(p, waves, fields), fields = fields), turn_round)
}

# Validates and writes a Mapping with its Exact rules fitted to its Fields.
store_mapping <- function(p, mapping, rules = stored_rules(p), fuzzy = stored_fuzzy(p)) {
  fields <- lapply(mapping$fields, unclass)
  names <- tolower(vapply(fields, `[[`, "", "name"))
  if (anyDuplicated(names)) fz_abort("FIELD_NAME_TAKEN", "Two Fields have the same name.")
  ran <- query_value(p$con, "SELECT inputs FROM matching_run")
  panel <- identical(mapping$datasets$mode, "panel")
  if (!is.na(ran) && identical(from_json(ran)$cleaning$datasets$mode, "panel") && !panel) {
    fz_abort("PANEL_CANNOT_GO_BACK", "A Panel that has run cannot go back to deduplicating or linking.")
  }
  if (panel) {
    for (f in fields) for (step in f$cleaning) check_step(p, step)
    return(write_mapping(p, list(datasets = panel_datasets(p, mapping$datasets$waves, fields), fields = fields),
      rules = rules, fuzzy = fuzzy))
  }
  ids <- mapping_ids(mapping$datasets)
  if (length(ids) == 2 && ids[1] == ids[2]) {
    fz_abort("DATASET_NOT_FOUND", "A Dataset cannot be linked with itself.")
  }
  columns_a <- column_names(p, ids[1])
  columns_b <- if (length(ids) > 1) column_names(p, ids[2]) else character()
  for (f in fields) {
    if (!all(unlist(f$sourceA) %in% columns_a) || !all(unlist(f$sourceB) %in% columns_b)) {
      fz_abort("COLUMN_NOT_FOUND", sprintf("A column of Field '%s' is not in its Dataset.", f$name))
    }
    for (step in f$cleaning) check_step(p, step)
  }
  write_mapping(p, list(datasets = mapping$datasets, fields = fields), rules = rules, fuzzy = fuzzy)
}

# Writes `mapping`, already checked, with Exact `rules` and `fuzzy` settings
# (the saved ones unless given) fitted to its Fields; `then` runs in the same
# transaction.
write_mapping <- function(p, mapping, then = NULL, rules = stored_rules(p), fuzzy = stored_fuzzy(p)) {
  fields <- mapping$fields
  rules <- fit_rules(rules, fields)
  in_transaction(p, {
    DBI::dbExecute(p$con, "DELETE FROM mapping")
    DBI::dbExecute(p$con, "INSERT INTO mapping (mapping) VALUES (?)", params = list(to_json(mapping)))
    write_rules(p, rules)
    if (!is.null(fuzzy)) write_fuzzy(p, fit_fuzzy(fuzzy, fields))
    for (sql in then) DBI::dbExecute(p$con, sql)
  })
  invisible(p)
}

# A Panel's `waves` checked and made whole (as the engine's panel_mapping):
# in date order, each giving every Field the columns it names, or else the
# Field's own (`sourceA`) when its Dataset has them all, or none.
panel_datasets <- function(p, waves, fields) {
  if (length(waves) < 2) fz_abort("TOO_FEW_WAVES", "A Panel needs two Waves or more.")
  dates <- vapply(waves, function(w) as.character(w$referenceDate), "")
  waves <- waves[order(dates, method = "radix")]
  dates <- sort(dates, method = "radix")
  if (anyDuplicated(dates)) fz_abort("WAVE_DATE_TAKEN", "Two Waves have the same reference date.")
  ids <- vapply(waves, function(w) as.numeric(w$dataset), 0)
  if (anyDuplicated(ids)) fz_abort("DATASET_IN_TWO_WAVES", "A Dataset can be in one Wave only.")
  waves <- lapply(waves, function(wave) {
    columns <- column_names(p, wave$dataset)
    present <- function(source) all(unlist(source) %in% columns)
    if (!all(vapply(wave$sources, present, TRUE)) || !present(c(wave$panelIdColumn, wave$householdColumn))) {
      fz_abort("COLUMN_NOT_FOUND", "A Wave names a column that is not in its Dataset.")
    }
    sources <- lapply(fields, function(f) {
      own <- wave$sources[[f$name]]
      as.list(as.character(unlist(if (!is.null(own)) own else if (present(f$sourceA)) f$sourceA)))
    })
    names(sources) <- vapply(fields, `[[`, "", "name")
    # Written as serde writes a BTreeMap: keys in byte order.
    sources <- sources[order(names(sources), method = "radix")]
    if (length(sources) == 0) sources <- structure(list(), names = character())
    out <- list(dataset = wave$dataset, referenceDate = wave$referenceDate, sources = sources,
      panelIdColumn = wave$panelIdColumn)
    if (!is.null(wave$householdColumn)) out$householdColumn <- wave$householdColumn
    out
  })
  list(mode = "panel", waves = waves)
}

# Dataset A, and B when linking.
mapping_ids <- function(datasets) {
  switch(datasets$mode,
    dedupe = datasets$dataset,
    link = c(datasets$a, datasets$b),
    fz_abort("PANEL_NOT_SUPPORTED", "This is not supported for Panels yet; use the Fuzzle app.")
  )
}

# Every Dataset taking part: a Panel's in date order.
dataset_ids <- function(datasets) {
  if (identical(datasets$mode, "panel")) vapply(datasets$waves, function(w) as.numeric(w$dataset), 0) else mapping_ids(datasets)
}

# The columns `field` reads in Dataset `id`: a Wave's own, or the Field's
# side A or B.
columns_in <- function(mapping, field, id) {
  if (identical(mapping$datasets$mode, "panel")) {
    wave <- Filter(function(w) w$dataset == id, mapping$datasets$waves)
    return(if (length(wave)) wave[[1]]$sources[[field$name]] else list())
  }
  ids <- mapping_ids(mapping$datasets)
  if (id == ids[1]) field$sourceA else if (length(ids) > 1 && id == ids[2]) field$sourceB else list()
}

# Years from Wave `a`'s reference date to Wave `b`'s.
years_between <- function(a, b) as.numeric(as.Date(b$referenceDate) - as.Date(a$referenceDate)) / 365.25

# A Dataset's column names, or DATASET_NOT_FOUND.
column_names <- function(p, id) {
  if (!query_value(p$con, "SELECT count(*) > 0 FROM datasets WHERE id = ?", list(id))) {
    fz_abort("DATASET_NOT_FOUND", sprintf("No dataset %s in this project.", id))
  }
  DBI::dbGetQuery(p$con, "SELECT name FROM dataset_columns WHERE dataset_id = ? ORDER BY position",
    params = list(id))$name
}

# `person_name` or `personName` as the app writes it.
field_type <- function(type) {
  camel <- gsub("_([a-z])", "\\U\\1", type, perl = TRUE)
  if (length(camel) != 1 || !camel %in% FIELD_TYPES) {
    fz_abort("UNKNOWN_FIELD_TYPE", sprintf("Unknown Field type '%s'.", format(type)))
  }
  camel
}

# --- Exact rules (fitting only; slice 3 adds the rest) ----------------------

stored_rules <- function(p) {
  json <- query_value(p$con, "SELECT rules FROM exact_rules")
  if (is.na(json)) list() else from_json(json)
}

# The saved fuzzy settings as stored, or NULL.
stored_fuzzy <- function(p) {
  json <- query_value(p$con, "SELECT settings FROM fuzzy_settings")
  if (is.na(json)) NULL else from_json(json)
}

write_rules <- function(p, rules) {
  DBI::dbExecute(p$con, "DELETE FROM exact_rules")
  DBI::dbExecute(p$con, "INSERT INTO exact_rules (rules) VALUES (?)", params = list(to_json(rules)))
}

# Whether a term's Field exists and, when it names a part, has that part.
term_is_valid <- function(term, fields) {
  any(vapply(fields, function(f) {
    f$name == term$field && (is.null(term$part) || term$part %in% part_names(f$fieldType))
  }, TRUE))
}

# Rules with every term `fields` no longer supports taken out; a rule left
# with no terms is switched off rather than dropped.
fit_rules <- function(rules, fields) {
  lapply(rules, function(rule) {
    rule$terms <- Filter(function(t) term_is_valid(t, fields), rule$terms)
    if (length(rule$terms) == 0) rule$enabled <- FALSE
    rule
  })
}
