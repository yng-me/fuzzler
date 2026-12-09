# Exact rules and matching settings (as the engine's rules.rs and exact.rs).

#' Exact rules
#'
#' An Exact rule is a named list of Fields, or Field parts, whose cleaned
#' values must all be equal, and filled, for two Records to match. A pair
#' matches when any switched-on rule holds. A value shared by more Records
#' than the Common-value limit (see [fz_save_match_settings()]) is skipped.
#'
#' @param name The rule's name, unique ignoring case.
#' @param ... The Fields it compares: Field names, or [fz_term()]s for a part
#'   such as a date's year.
#' @param enabled Whether the rule runs.
#' @return `fz_exact_rule()`: a `fz_exact_rule`. `fz_exact_rules()`: a
#'   list of them. `fz_save_exact_rules()`: `p`, invisibly.
#' @export
#' @examples
#' fz_exact_rule("same id", "national_id")
#' fz_exact_rule("name and birth year", "family_name", fz_term("dob", "year"))
fz_exact_rule <- function(name, ..., enabled = TRUE) {
  terms <- lapply(list(...), function(t) if (inherits(t, "fuzzle_term")) unclass(t) else unclass(fz_term(t)))
  structure(list(name = name, enabled = isTRUE(enabled), terms = terms), class = "fuzzle_exact_rule")
}

#' @rdname fz_exact_rule
#' @param field A Field's name.
#' @param part One of its parts, such as `"year"` of a date or `"family"` of a
#'   person name; `NULL` for the whole value.
#' @export
fz_term <- function(field, part = NULL) {
  structure(list(field = field, part = part), class = "fuzzle_term")
}

#' @export
print.fuzzle_exact_rule <- function(x, ...) {
  terms <- vapply(x$terms, function(t) if (is.null(t$part)) t$field else paste0(t$field, "$", t$part), "")
  cat(sprintf("<fuzzle exact rule> %s%s: %s\n", x$name, if (!x$enabled) " (off)" else "",
    paste(terms, collapse = " + ")))
  invisible(x)
}

#' @rdname fz_exact_rule
#' @inheritParams fz_close_project
#' @export
fz_exact_rules <- function(p) {
  check_project(p)
  lapply(stored_rules(p), structure, class = "fuzzle_exact_rule")
}

#' @rdname fz_exact_rule
#' @param rules A list of rules from `fz_exact_rule()`, in order.
#' @export
fz_save_exact_rules <- function(p, rules) {
  check_project(p)
  if (inherits(rules, "fuzzle_exact_rule")) rules <- list(rules)
  rules <- lapply(rules, unclass)
  fields <- fz_mapping(p)$fields
  names <- character()
  for (rule in rules) {
    name <- tolower(trimws(rule$name))
    has_terms <- !rule$enabled || length(rule$terms) > 0
    valid <- all(vapply(rule$terms, term_is_valid, TRUE, fields = fields))
    if (!nzchar(name) || name %in% names || !has_terms || !valid) {
      fz_abort("RULE_INVALID", sprintf("Exact rule '%s' is unnamed, named twice, empty, or names a Field or part the Mapping lacks.", rule$name))
    }
    names <- c(names, name)
  }
  # A rule's terms with no part are stored with `"part": null`, as the app stores them.
  rules <- lapply(rules, function(r) {
    r$terms <- lapply(r$terms, function(t) list(field = t$field, part = t$part))
    r[c("name", "enabled", "terms")]
  })
  in_transaction(p, write_rules(p, rules))
  invisible(p)
}

#' Matching settings
#'
#' @inheritParams fz_close_project
#' @param common_value_limit A value shared by more Records than this is
#'   skipped by an Exact rule: it would pair everyone who has it, such as a
#'   shared office email.
#' @param large_group_size Match groups with more Records than this are
#'   flagged for a look.
#' @return `fz_match_settings()`: a list of the settings.
#'   `fz_save_match_settings()`: `p`, invisibly.
#' @export
#' @examples
#' p <- fz_create_project(tempfile(fileext = ".fuzzle"))
#' fz_save_match_settings(p, common_value_limit = 100)
#' fz_match_settings(p)
#' fz_close_project(p)
fz_match_settings <- function(p) {
  check_project(p)
  json <- query_value(p$con, "SELECT settings FROM match_settings")
  if (is.na(json)) return(list(commonValueLimit = 1000L, largeGroupSize = 10L))
  from_json(json)
}

#' @rdname fz_match_settings
#' @export
fz_save_match_settings <- function(p, common_value_limit = 1000, large_group_size = 10) {
  check_project(p)
  json <- to_json(list(commonValueLimit = as.integer(common_value_limit), largeGroupSize = as.integer(large_group_size)))
  in_transaction(p, {
    DBI::dbExecute(p$con, "DELETE FROM match_settings")
    DBI::dbExecute(p$con, "INSERT INTO match_settings (settings) VALUES (?)", params = list(json))
  })
  invisible(p)
}

# The cleaned-table column a term compares.
term_column <- function(term) {
  sql_identifier(if (is.null(term$part)) term$field else paste0(term$field, "__", term$part))
}

# SQL finding one rule's pairs: statements preparing its keys, which leave the
# values shared by more than `limit` Records, counted across both Datasets,
# in `exact_common`; then a SELECT of the pairs (a, b).
rule_sql <- function(rule, left, right, limit) {
  columns <- vapply(rule$terms, term_column, "")
  keys <- sprintf("k%d", seq_along(columns) - 1L)
  select <- paste(columns, "AS", keys, collapse = ", ")
  filled <- paste(columns, "IS NOT NULL", collapse = " AND ")
  key_list <- paste(keys, collapse = ", ")
  equal <- function(a, b) paste(sprintf("%s.%s = %s.%s", a, keys, b, keys), collapse = " AND ")
  if (!is.null(right)) {
    y_table <- "exact_y"
    make_y <- sprintf("CREATE OR REPLACE TEMP TABLE exact_y AS SELECT record_id, %s FROM %s WHERE %s", select, right, filled)
    all_keys <- sprintf("SELECT %s FROM exact_x UNION ALL SELECT %s FROM exact_y", key_list, key_list)
    once <- ""
  } else {
    # Deduplicating compares a Dataset with itself, so each pair is taken once.
    y_table <- "exact_x"
    make_y <- NULL
    all_keys <- sprintf("SELECT %s FROM exact_x", key_list)
    once <- "AND x.record_id < y.record_id"
  }
  prepare <- c(
    sprintf("CREATE OR REPLACE TEMP TABLE exact_x AS SELECT record_id, %s FROM %s WHERE %s", select, left, filled),
    make_y,
    sprintf("CREATE OR REPLACE TEMP TABLE exact_common AS SELECT %s FROM (%s) GROUP BY ALL HAVING count(*) > %s",
      key_list, all_keys, format(limit, scientific = FALSE))
  )
  pairs <- sprintf("SELECT x.record_id AS a, y.record_id AS b
         FROM exact_x x JOIN %s y ON %s %s
         WHERE NOT EXISTS (SELECT 1 FROM exact_common c WHERE %s)", y_table, equal("x", "y"), once, equal("x", "c"))
  list(prepare = prepare, pairs = pairs)
}
