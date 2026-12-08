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

# Validates and writes a Mapping with its Exact rules fitted to its Fields.
store_mapping <- function(p, mapping) {
  fields <- lapply(mapping$fields, unclass)
  names <- tolower(vapply(fields, `[[`, "", "name"))
  if (anyDuplicated(names)) fz_abort("FIELD_NAME_TAKEN", "Two Fields have the same name.")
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
  mapping <- list(datasets = mapping$datasets, fields = fields)
  rules <- fit_rules(stored_rules(p), fields)
  fuzzy <- query_value(p$con, "SELECT settings FROM fuzzy_settings")
  in_transaction(p, {
    DBI::dbExecute(p$con, "DELETE FROM mapping")
    DBI::dbExecute(p$con, "INSERT INTO mapping (mapping) VALUES (?)", params = list(to_json(mapping)))
    write_rules(p, rules)
    if (!is.na(fuzzy)) write_fuzzy(p, fit_fuzzy(from_json(fuzzy), fields))
  })
  invisible(p)
}

# Dataset A, and B when linking.
mapping_ids <- function(datasets) {
  switch(datasets$mode,
    dedupe = datasets$dataset,
    link = c(datasets$a, datasets$b),
    fz_abort("PANEL_NOT_SUPPORTED", "Panel projects are not supported yet.")
  )
}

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
