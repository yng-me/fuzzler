# Fuzzy matching settings (as the engine's fuzzy.rs): how Candidate pairs are
# found, how each Field is compared and weighed, Hard rules and thresholds.

COMPARATORS <- c(
  "jaroWinkler", "personName", "date", "address", "id", "email", "phone", "postcode",
  "organisation", "exact", "distance", "areaCode", "age"
)
TRANSFORMS <- c("whole", "firstChars", "soundex", "doubleMetaphone", "year", "gridCell", "firstLevels")
DEFAULT_DISTANCE <- list(exact = 50L, close = 250L, partial = 1000L)

#' Blocking rules and keys
#'
#' A Blocking rule is a named list of keys that must all be equal for two
#' Records to become a Candidate pair; only Candidate pairs are compared and
#' scored. A key is a Field, or one of its parts, optionally transformed: its
#' first characters, its Soundex or Double Metaphone code, a date's year, the
#' Grid cell a point falls in (points in neighbouring cells share a Block
#' too), or an Area code's first levels. A key value shared by more Records
#' than the Common-value limit is skipped.
#'
#' @param name The rule's name.
#' @param ... Its keys, from `fz_key()`, or Field names for whole values.
#' @param enabled Whether the rule runs.
#' @param field A Field's name.
#' @param part One of its parts, or `NULL` for the whole value.
#' @param transform One of `"whole"`, `"first_chars"`, `"soundex"`,
#'   `"double_metaphone"`, `"year"`, `"grid_cell"` or `"first_levels"`.
#' @param count Characters for `"first_chars"`, levels for `"first_levels"`.
#' @param metres The Grid cell's size, for `"grid_cell"`.
#' @return A `fuzzle_blocking_rule`, or a key.
#' @export
#' @examples
#' fz_blocking_rule("family name sound and birth year",
#'   fz_key("name", "family", "soundex"), fz_key("dob", transform = "year"))
fz_blocking_rule <- function(name, ..., enabled = TRUE) {
  keys <- lapply(list(...), function(k) if (is.character(k)) fz_key(k) else k)
  structure(list(name = name, enabled = isTRUE(enabled), keys = lapply(keys, unclass)),
    class = "fuzzle_blocking_rule")
}

#' @rdname fz_blocking_rule
#' @export
fz_key <- function(field, part = NULL, transform = "whole", count = NULL, metres = NULL) {
  kind <- camel(transform)
  if (!kind %in% TRANSFORMS) fz_abort("UNKNOWN_KEY_TRANSFORM", sprintf("Unknown key transform '%s'.", transform))
  transform <- switch(kind,
    firstChars = , firstLevels = list(kind = kind, count = as.integer(count %||% fz_abort("ARGUMENT_MISSING", "`count` is needed."))),
    gridCell = list(kind = kind, metres = as.integer(metres %||% fz_abort("ARGUMENT_MISSING", "`metres` is needed."))),
    list(kind = kind)
  )
  list(field = field, part = part, transform = transform)
}

#' @export
print.fuzzle_blocking_rule <- function(x, ...) {
  keys <- vapply(x$keys, function(k) {
    t <- k$transform
    sprintf("%s%s%s", k$field, if (is.null(k$part)) "" else paste0("$", k$part),
      if (t$kind == "whole") "" else sprintf(" [%s%s]", t$kind,
        if (length(t) > 1) paste0(" ", t[[2]]) else ""))
  }, "")
  cat(sprintf("<fuzzle blocking rule> %s%s: %s\n", x$name, if (!x$enabled) " (off)" else "",
    paste(keys, collapse = " + ")))
  invisible(x)
}

#' How a Field is compared and weighed
#'
#' Each scored Field has a Comparator that sets its Comparison level (exact,
#' close, partial, disagree or missing), and a weight. Comparators that
#' measure a similarity have cut-offs for close and partial. Anything left
#' `NULL` takes the default for the Field's type.
#'
#' Comparators: `"jaro_winkler"`, `"person_name"`, `"date"`, `"address"`,
#' `"id"`, `"email"`, `"phone"`, `"postcode"`, `"organisation"`, `"exact"`,
#' `"distance"` (with `distance`), `"area_code"` and `"age"`.
#'
#' @param field A Field's name.
#' @param comparator The Comparator.
#' @param weight How much the Field's agreement counts.
#' @param close,partial Similarity cut-offs, from 0 to 1.
#' @param distance For `"distance"`: metres within which two points are
#'   exact, close and partial, as `c(exact = 50, close = 250, partial = 1000)`.
#' @param enabled Whether the Field is scored.
#' @param term_frequency Under probabilistic scoring, weigh an exact
#'   agreement by how rare the shared value is.
#' @return A `fuzzle_comparison`.
#' @export
#' @examples
#' fz_comparison("name", "person_name", weight = 3)
#' fz_comparison("dob", close = 0.9, partial = 0.8)
fz_comparison <- function(field, comparator = NULL, weight = NULL, close = NULL, partial = NULL,
                          distance = NULL, enabled = TRUE, term_frequency = FALSE) {
  if (!is.null(comparator)) {
    comparator <- camel(comparator)
    if (!comparator %in% COMPARATORS) fz_abort("UNKNOWN_COMPARATOR", sprintf("Unknown Comparator '%s'.", comparator))
  }
  structure(list(field = field, comparator = comparator, weight = weight, close = close,
    partial = partial, distance = distance, enabled = enabled, term_frequency = term_frequency),
    class = "fuzzle_comparison")
}

#' Hard rules
#'
#' A Hard rule makes a pair a Non-match, whatever its Score or Exact rules
#' say, when its condition holds: the Field's values are both filled and
#' differ, or are numbers (or years) more than `amount` apart. A Verdict
#' overrides it.
#'
#' @param field A Field's name.
#' @param part One of its parts, or `NULL`.
#' @param amount `NULL` for "differs", or the most two values may be apart.
#' @param enabled Whether the rule applies.
#' @return A `fuzzle_hard_rule`.
#' @export
#' @examples
#' # birth years more than a year apart can never match
#' fz_hard_rule("dob", "year", amount = 1)
fz_hard_rule <- function(field, part = NULL, amount = NULL, enabled = TRUE) {
  condition <- if (is.null(amount)) list(kind = "differs") else list(kind = "differsByMoreThan", amount = as.numeric(amount))
  structure(list(field = field, part = part, condition = condition, enabled = isTRUE(enabled)),
    class = "fuzzle_hard_rule")
}

#' Fuzzy matching settings
#'
#' `fz_save_fuzzy_settings()` replaces how Candidate pairs are found and
#' scored. Pairs scoring at least `upper_threshold` are a Match, below
#' `lower_threshold` a Non-match, and between the two Review. Pairs scoring
#' below `keep_from` are counted but not kept, so thresholds can move down to
#' it later without running again. A Field given no comparison is compared
#' with its type's defaults. `fz_fuzzy_settings()` returns the saved settings,
#' with a comparison for every Field in the Mapping's order.
#'
#' @inheritParams fz_close_project
#' @param blocking_rules A list of rules from [fz_blocking_rule()].
#' @param comparisons A list from [fz_comparison()].
#' @param hard_rules A list from [fz_hard_rule()].
#' @param upper_threshold,lower_threshold,keep_from Scores from 0 to 100.
#' @param one_to_one When linking, let each Record keep only its
#'   best-scoring Match.
#' @param scoring `"weighted"` (each Field's weight times the credit its level
#'   earns) or `"probabilistic"`.
#' @return `fz_save_fuzzy_settings()`: `p`, invisibly. `fz_fuzzy_settings()`:
#'   the settings as a list in the app's shape, or `NULL`.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_fuzzy_settings(p)$upperThreshold
#' fz_close_project(p)
fz_save_fuzzy_settings <- function(p, blocking_rules, comparisons = list(), hard_rules = list(),
                                   upper_threshold = 85, lower_threshold = 60, keep_from = 40,
                                   one_to_one = FALSE, scoring = "weighted") {
  check_project(p)
  fields <- fz_mapping(p)$fields
  if (inherits(blocking_rules, "fuzzle_blocking_rule")) blocking_rules <- list(blocking_rules)
  if (inherits(comparisons, "fuzzle_comparison")) comparisons <- list(comparisons)
  if (inherits(hard_rules, "fuzzle_hard_rule")) hard_rules <- list(hard_rules)
  by_field <- lapply(comparisons, function(c) {
    f <- Filter(function(f) f$name == c$field, fields)
    if (length(f) == 0) fz_abort("SETTINGS_INVALID", sprintf("No Field '%s' in the Mapping.", c$field))
    field_scoring(f[[1]], c)
  })
  settings <- list(
    blockingRules = lapply(blocking_rules, unclass),
    comparisons = by_field,
    hardRules = lapply(hard_rules, function(h) unclass(h)[c("field", "part", "condition", "enabled")]),
    upperThreshold = as.integer(upper_threshold),
    lowerThreshold = as.integer(lower_threshold),
    keepFrom = as.integer(keep_from),
    oneToOne = isTRUE(one_to_one),
    scoring = match.arg(scoring, c("weighted", "probabilistic"))
  )
  settings <- fit_fuzzy(settings, lapply(fields, unclass))
  if (!fuzzy_valid(settings, fields)) {
    fz_abort("SETTINGS_INVALID", "The fuzzy settings name a Field or part the Mapping lacks, or have crossed thresholds, a negative weight, or cut-offs out of order.")
  }
  in_transaction(p, write_fuzzy(p, settings))
  invisible(p)
}

#' @rdname fz_save_fuzzy_settings
#' @export
fz_fuzzy_settings <- function(p) {
  check_project(p)
  json <- query_value(p$con, "SELECT settings FROM fuzzy_settings")
  if (is.na(json)) return(NULL)
  settings <- from_json(json)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) return(settings)
  # A Field the saved settings leave out shows with its type's defaults but
  # switched off, so reading never changes a Score.
  saved <- settings$comparisons
  settings$comparisons <- lapply(mapping$fields, function(f) {
    hit <- Filter(function(c) c$field == f$name, saved)
    if (length(hit)) hit[[1]] else utils::modifyList(default_scoring(f), list(enabled = FALSE))
  })
  settings
}

write_fuzzy <- function(p, settings) {
  DBI::dbExecute(p$con, "DELETE FROM fuzzy_settings")
  DBI::dbExecute(p$con, "INSERT INTO fuzzy_settings (settings) VALUES (?)", params = list(to_json(settings)))
}

# A Field's comparison, from what `given` sets and its type's defaults.
field_scoring <- function(field, given = NULL) {
  default <- default_scoring(field)
  if (is.null(given)) return(default)
  comparator <- if (is.null(given$comparator)) default$comparator else if (given$comparator == "distance") {
    list(distance = lapply(as.list(given$distance %||% unlist(DEFAULT_DISTANCE))[c("exact", "close", "partial")], as.integer))
  } else given$comparator
  cutoffs <- default_cutoffs(comparator)
  list(
    field = field$name,
    enabled = isTRUE(given$enabled),
    comparator = comparator,
    weight = as.numeric(given$weight %||% default$weight),
    cutoffs = list(close = as.numeric(given$close %||% cutoffs$close), partial = as.numeric(given$partial %||% cutoffs$partial)),
    termFrequency = isTRUE(given$term_frequency)
  )
}

# How a Field is compared unless the user says otherwise.
default_scoring <- function(field) {
  comparator <- default_comparator(field$fieldType)
  list(field = field$name, enabled = TRUE, comparator = comparator,
    weight = default_weight(field$fieldType), cutoffs = default_cutoffs(comparator), termFrequency = FALSE)
}

default_comparator <- function(type) {
  switch(type,
    personName = , givenName = , familyName = "personName",
    organisationName = "organisation", date = "date", address = "address", postcode = "postcode",
    coordinates = list(distance = DEFAULT_DISTANCE), areaCode = "areaCode", age = "age", id = "id",
    phone = "phone", email = "email", freeText = "jaroWinkler", categorical = "exact")
}

default_weight <- function(type) {
  if (type %in% c("id", "email", "date")) 3
  else if (type %in% c("personName", "givenName", "familyName", "phone", "postcode")) 2
  else 1
}

default_cutoffs <- function(comparator) {
  if (is.character(comparator) && comparator %in% c("address", "organisation")) list(close = 0.8, partial = 0.6)
  else list(close = 0.95, partial = 0.88)
}

comparator_kind <- function(comparator) if (is.list(comparator)) names(comparator)[1] else comparator

# Whether `fields` has Field `name` and, when given, that part of it.
refers_to <- function(fields, name, part = NULL) {
  any(vapply(fields, function(f) f$name == name && (is.null(part) || part %in% part_names(f$fieldType)), TRUE))
}

fuzzy_valid <- function(s, fields) {
  between <- function(x) is.numeric(x) && x >= 0 && x <= 1
  s$upperThreshold <= 100 && s$lowerThreshold <= s$upperThreshold && s$keepFrom <= s$lowerThreshold &&
    s$keepFrom >= 0 &&
    all(vapply(s$comparisons, function(c) refers_to(fields, c$field) && is.finite(c$weight) && c$weight >= 0 &&
      between(c$cutoffs$partial) && between(c$cutoffs$close) && c$cutoffs$partial <= c$cutoffs$close, TRUE)) &&
    all(vapply(unlist(lapply(s$blockingRules, `[[`, "keys"), recursive = FALSE),
      function(k) refers_to(fields, k$field, k$part), TRUE)) &&
    all(vapply(s$hardRules, function(h) refers_to(fields, h$field, h$part), TRUE))
}

# The settings without references `fields` no longer supports, and with a
# comparison for each new Field. A Blocking rule left with no keys is
# switched off rather than dropped.
fit_fuzzy <- function(settings, fields) {
  settings$blockingRules <- lapply(settings$blockingRules, function(r) {
    r$keys <- Filter(function(k) refers_to(fields, k$field, k$part), r$keys)
    if (length(r$keys) == 0) r$enabled <- FALSE
    r
  })
  settings$comparisons <- Filter(function(c) refers_to(fields, c$field), settings$comparisons)
  for (f in fields) {
    if (!any(vapply(settings$comparisons, function(c) c$field == f$name, TRUE))) {
      settings$comparisons[[length(settings$comparisons) + 1]] <- default_scoring(f)
    }
  }
  settings$hardRules <- Filter(function(h) refers_to(fields, h$field, h$part), settings$hardRules)
  settings
}

# `first_chars` or `firstChars` as the app writes it.
camel <- function(x) gsub("_([a-z])", "\\U\\1", x, perl = TRUE)

# A number as Rust's `Display` writes it: the shortest text that reads back
# as the same double, never in exponent form. DuckDB reads `2` as an integer
# and `0.95` as a decimal, so the text decides how a Score is worked out.
rust_num <- function(x) {
  if (is.integer(x) || (x == trunc(x) && abs(x) < 1e15)) return(format(x, scientific = FALSE))
  for (digits in 1:17) if (as.numeric(sprintf("%.*g", digits, x)) == x) break
  format(x, digits = digits, scientific = FALSE)
}

# A number as Rust's `{:e}` writes it, such as `2.5e0` or `-3e-1`.
rust_exp <- function(x) {
  if (x == 0) return("0e0")
  for (digits in 1:17) if (as.numeric(sprintf("%.*e", digits - 1L, x)) == x) break
  parts <- strsplit(sprintf("%.*e", digits - 1L, x), "e")[[1]]
  paste0(parts[1], "e", as.integer(parts[2]))
}
