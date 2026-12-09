# Column profiles and Field suggestions, to guide matching setup (as the
# engine's profile.rs and suggest.rs).

PROFILE_SAMPLES <- 5L
PROFILE_TOP_VALUES <- 20L
# The share of filled values, in percent, that must fit a kind for it to be suggested.
KIND_THRESHOLD_PERCENT <- 95
# Value kinds to try, most specific first, each with a test over `value`.
KIND_TESTS <- c(
  integer = r"(regexp_full_match(trim(value), '[+-]?[0-9]+'))",
  decimal = r"(regexp_full_match(trim(value), '[+-]?([0-9]+\.?[0-9]*|\.[0-9]+)'))",
  date = "coalesce(try_strptime(trim(value), '%Y-%m-%d'), try_strptime(trim(value), '%d/%m/%Y'),
                  try_strptime(trim(value), '%m/%d/%Y')) IS NOT NULL",
  email = r"(regexp_full_match(trim(value), '[^@\s]+@[^@\s]+\.[^@\s]+'))"
)
# The share of filled integer values, in percent, that must be distinct for a
# column to look like an ID.
ID_DISTINCT_PERCENT <- 95
# How alike two normalised column names must be, by Jaro-Winkler, to pair up.
NEAR_NAME <- 0.9
# Normalised column names that mean the same thing, by the standard Field
# name and the type they suggest.
SYNONYMS <- list(
  list("given_name", "givenName", c("givenname", "firstname", "forename", "fname", "first")),
  list("family_name", "familyName", c("familyname", "surname", "lastname", "lname", "last")),
  list("full_name", "personName", c("fullname", "name", "personname")),
  list("date_of_birth", "date", c("dateofbirth", "dob", "birthdate", "birthday")),
  list("email", "email", c("email", "emailaddress", "mail")),
  list("phone", "phone", c("phone", "phonenumber", "telephone", "tel", "mobile", "mobilenumber", "cell")),
  list("postcode", "postcode", c("postcode", "postalcode", "zip", "zipcode")),
  list("address", "address", c("address", "addr", "streetaddress", "address1", "addressline1")),
  list("organisation_name", "organisationName", c("organisation", "organization", "organisationname",
    "organizationname", "company", "companyname", "employer", "business", "businessname")),
  list("gender", "categorical", c("gender", "sex"))
)

#' Column profiles
#'
#' Summarises each column of a Dataset's values to guide matching setup, and
#' saves the result, which [fz_suggest_fields()] reads. Blank values (missing
#' or only whitespace) are counted but left out of every other figure.
#'
#' @inheritParams fz_records
#' @return A data frame with a row per column: `name`, `row_count`,
#'   `blank_count`, `approx_distinct`, `min_length`, `max_length`,
#'   `value_kind` (`"integer"`, `"decimal"`, `"date"`, `"email"` or `"text"`,
#'   the kind 95% of filled values fit), `samples` (a list of the first
#'   distinct values in Record order) and `top_values` (a list of data frames
#'   of the most common `value`s and their `count`).
#' @export
#' @example man-roxygen/ex-import.R
#' @examples
#' fz_profile(p, "clinic")[, c("name", "blank_count", "value_kind")]
#' fz_close_project(p)
fz_profile <- function(p, dataset) {
  check_project(p)
  id <- dataset_id(p, dataset)
  started <- proc.time()[["elapsed"]]
  profiles <- lapply(column_names(p, id), function(column) profile_column(p, id, column))
  in_transaction(p, {
    DBI::dbExecute(p$con, "INSERT OR REPLACE INTO dataset_profiles (dataset_id, profile) VALUES (?, ?)",
      params = list(id, to_json(profiles)))
    DBI::dbExecute(p$con, "INSERT INTO dataset_timings (dataset_id, profile_ms) VALUES (?, ?)
      ON CONFLICT (dataset_id) DO UPDATE SET profile_ms = excluded.profile_ms",
      params = list(id, round((proc.time()[["elapsed"]] - started) * 1000)))
  })
  profiles_frame(profiles)
}

# One column's profile, in the engine's ColumnProfile shape.
profile_column <- function(p, id, column) {
  values <- sprintf("WITH all_values AS (SELECT record_id, CAST(%s AS VARCHAR) AS value FROM %s),
      filled AS (SELECT * FROM all_values WHERE trim(value) <> '')", sql_identifier(column), raw_table(id))
  figures <- DBI::dbGetQuery(p$con, sprintf("%s SELECT (SELECT count(*) FROM all_values)::DOUBLE AS rows,
      count(*)::DOUBLE AS filled, approx_count_distinct(value)::DOUBLE AS distinct_values,
      min(length(value))::DOUBLE AS min_length, max(length(value))::DOUBLE AS max_length, %s FROM filled",
    values, paste(sprintf("(count(*) FILTER (%s))::DOUBLE AS %s", KIND_TESTS, names(KIND_TESTS)), collapse = ", ")))
  fits <- unlist(figures[names(KIND_TESTS)])
  kind <- names(KIND_TESTS)[figures$filled > 0 & fits * 100 >= figures$filled * KIND_THRESHOLD_PERCENT][1]
  samples <- DBI::dbGetQuery(p$con, sprintf("%s SELECT value FROM filled GROUP BY value ORDER BY min(record_id) LIMIT %d",
    values, PROFILE_SAMPLES))$value
  top <- DBI::dbGetQuery(p$con, sprintf("%s SELECT value, count(*)::DOUBLE AS n FROM filled
      GROUP BY value ORDER BY n DESC, value LIMIT %d", values, PROFILE_TOP_VALUES))
  list(name = column, rowCount = figures$rows, blankCount = figures$rows - figures$filled,
    approxDistinct = figures$distinct_values,
    minLength = if (is.na(figures$min_length)) NULL else figures$min_length,
    maxLength = if (is.na(figures$max_length)) NULL else figures$max_length,
    valueKind = if (is.na(kind)) "text" else kind, samples = as.list(samples),
    topValues = lapply(seq_len(nrow(top)), function(i) list(value = top$value[i], count = top$n[i])))
}

# Profiles in the engine's shape as a data frame.
profiles_frame <- function(profiles) {
  number <- function(key) vapply(profiles, function(x) as.numeric(x[[key]] %||% NA), 0)
  data.frame(
    name = vapply(profiles, `[[`, "", "name"),
    row_count = number("rowCount"),
    blank_count = number("blankCount"),
    approx_distinct = number("approxDistinct"),
    min_length = number("minLength"),
    max_length = number("maxLength"),
    value_kind = vapply(profiles, `[[`, "", "valueKind"),
    samples = I(lapply(profiles, function(x) as.character(unlist(x$samples)))),
    top_values = I(lapply(profiles, function(x) data.frame(
      value = as.character(vapply(x$topValues, `[[`, "", "value")),
      count = as.numeric(vapply(x$topValues, function(v) as.numeric(v$count), 0)))))
  )
}

# A Dataset's saved profiles, in the engine's shape; none before profiling.
saved_profiles <- function(p, id) {
  json <- query_value(p$con, "SELECT profile FROM dataset_profiles WHERE dataset_id = ?", list(id))
  if (is.na(json)) list() else from_json(json)
}

#' Suggest Fields
#'
#' Drafts Fields for matching Dataset `a` with itself, or with `b`, for you to
#' check and pass to [fz_save_mapping()]; nothing is saved. Columns are
#' named and typed by what their names mean (`First Name`, `forename` and
#' `fname` all suggest `given_name`), else by their saved profile (see
#' [fz_profile()]): emails, dates, and integers nearly all distinct as IDs;
#' else as free text. Deduplicating, every column but the Source ID gets a
#' Field. Linking, columns pair up by meaning, then by nearly identical names,
#' and a column with no partner gets none. For a Panel, suggest from its
#' first Wave.
#'
#' @inheritParams fz_choose_datasets
#' @return A list of `fuzzle_field`s, each with the type's default Cleaning.
#' @export
#' @example man-roxygen/ex-import.R
#' @examples
#' fz_suggest_fields(p, "clinic", "registry")
#' fz_close_project(p)
fz_suggest_fields <- function(p, a, b = NULL) {
  check_project(p)
  a <- dataset_id(p, a)
  fields <- if (is.null(b)) suggest_for_dedupe(p, a) else suggest_for_link(p, a, dataset_id(p, b))
  # Repeated names are numbered: `given_name`, `given_name_2`.
  used <- character()
  for (i in seq_along(fields)) {
    base <- fields[[i]]$name
    name <- base
    n <- 1L
    while (tolower(name) %in% used) {
      n <- n + 1L
      name <- paste0(base, "_", n)
    }
    used <- c(used, tolower(name))
    fields[[i]]$name <- name
  }
  fields
}

# A column as suggestion sees it: its normalised name, and the Field name and
# type its synonym group gives, else its snake-case name and no type.
name_candidate <- function(column) {
  normalised <- tolower(gsub("[^A-Za-z0-9]", "", column, perl = TRUE))
  for (s in SYNONYMS) {
    if (normalised %in% s[[3]]) return(list(column = column, normalised = normalised, name = s[[1]], type = s[[2]]))
  }
  parts <- strsplit(column, "[^A-Za-z0-9]", perl = TRUE)[[1]]
  list(column = column, normalised = normalised, name = tolower(paste(parts[nzchar(parts)], collapse = "_")), type = NULL)
}

# The Field type a column's profile suggests, or NULL.
profiled_type <- function(profiles, column) {
  hit <- Filter(function(x) identical(x$name, column), profiles)
  if (length(hit) == 0) return(NULL)
  profile <- hit[[1]]
  filled <- profile$rowCount - profile$blankCount
  switch(profile$valueKind,
    email = "email",
    date = "date",
    integer = if (profile$approxDistinct * 100 >= filled * ID_DISTINCT_PERCENT) "id",
    NULL)
}

suggest_for_dedupe <- function(p, id) {
  source_id <- query_value(p$con, "SELECT source_id_columns FROM datasets WHERE id = ?", list(id))
  source_id <- if (is.na(source_id)) list() else from_json(source_id)
  profiles <- saved_profiles(p, id)
  columns <- setdiff(column_names(p, id), unlist(source_id))
  lapply(columns, function(column) {
    candidate <- name_candidate(column)
    fz_field(candidate$name, candidate$type %||% profiled_type(profiles, column) %||% "freeText", a = column)
  })
}

suggest_for_link <- function(p, a, b) {
  xs <- lapply(column_names(p, a), name_candidate)
  ys <- lapply(column_names(p, b), name_candidate)
  partner <- rep(NA_integer_, length(xs))
  taken <- rep(FALSE, length(ys))
  # Same standard name first, in A's column order.
  for (i in seq_along(xs)) {
    j <- which(!taken & vapply(ys, `[[`, "", "name") == xs[[i]]$name)[1]
    if (!is.na(j)) {
      partner[i] <- j
      taken[j] <- TRUE
    }
  }
  # Then nearly identical names, closest first.
  pairs <- expand.grid(j = which(!taken), i = which(is.na(partner)))[c("i", "j")]
  if (nrow(pairs) > 0) {
    pairs$similarity <- DBI::dbGetQuery(p$con, "SELECT jaro_winkler_similarity(?, ?) AS s",
      params = list(vapply(xs[pairs$i], `[[`, "", "normalised"), vapply(ys[pairs$j], `[[`, "", "normalised")))$s
    pairs <- pairs[pairs$similarity >= NEAR_NAME, ]
    pairs <- pairs[order(-pairs$similarity, method = "radix"), ]
    for (k in seq_len(nrow(pairs))) {
      if (is.na(partner[pairs$i[k]]) && !taken[pairs$j[k]]) {
        partner[pairs$i[k]] <- pairs$j[k]
        taken[pairs$j[k]] <- TRUE
      }
    }
  }
  profiles_a <- saved_profiles(p, a)
  profiles_b <- saved_profiles(p, b)
  lapply(which(!is.na(partner)), function(i) {
    x <- xs[[i]]
    y <- ys[[partner[i]]]
    # Named and typed after whichever side belongs to a synonym group.
    named <- if (!is.null(x$type) || is.null(y$type)) x else y
    type <- named$type %||% profiled_type(profiles_a, x$column) %||% profiled_type(profiles_b, y$column) %||% "freeText"
    fz_field(named$name, type, a = x$column, b = y$column)
  })
}
