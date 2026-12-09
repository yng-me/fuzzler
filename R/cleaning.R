# Cleaning (as the engine's cleaning.rs and apply.rs): steps compile to one
# DuckDB expression, written exactly as the engine writes it, so cleaned
# values match the app's.

PREVIEW_RECORDS <- 50L

TITLES <- c("mr", "mrs", "ms", "miss", "mx", "dr", "prof", "sir", "dame", "lord", "lady", "rev", "revd", "fr")
NAME_SUFFIXES <- c("jr", "jnr", "sr", "snr", "ii", "iii", "iv", "phd", "md", "esq", "obe", "mbe", "cbe")
ADDRESS_WORDS <- c(
  street = "st", road = "rd", avenue = "ave", lane = "ln", drive = "dr", court = "ct",
  place = "pl", crescent = "cres", close = "cl", terrace = "tce", square = "sq",
  gardens = "gdns", grove = "gr", boulevard = "blvd", highway = "hwy", parkway = "pkwy",
  apartment = "apt", suite = "ste", building = "bldg", floor = "fl"
)
UK_POSTCODE <- "\\b[a-z]{1,2}[0-9][a-z0-9]? ?[0-9][a-z]{2}\\b"
US_ZIP <- "\\b([0-9]{5})( [0-9]{4})?$"
UNIT_NUMBER <- "\\b(flat|apt|unit|ste) [0-9]+[a-z]?\\b"
PLACEHOLDER_DATES <- c("1900-01-01", "9999-12-31")
ORGANISATION_ABBREVIATIONS <- c(
  intl = "international", mfg = "manufacturing", bros = "brothers", svcs = "services",
  svc = "service", assoc = "association", dept = "department", natl = "national",
  univ = "university", grp = "group", hldgs = "holdings", mgmt = "management", tech = "technology"
)
STOP_WORDS <- c("the", "and", "of", "for", "at")
LEGAL_SUFFIXES <- c(
  "ltd", "limited", "plc", "llp", "lp", "llc", "inc", "incorporated", "corp", "corporation",
  "co", "company", "pty", "pte", "gmbh", "ag", "cic", "cio", "dac", "uc", "nl"
)
PLACEHOLDERS <- c("N/A", "NA", "NULL", "NONE", "UNKNOWN", "-", "?", ".", "0000-00-00")

#' Cleaning steps
#'
#' Each step turns a Field's values into more comparable ones; a Field's
#' steps run in order, and leave the imported data unchanged. Every step can
#' be switched off with `enabled = FALSE` without losing its settings.
#'
#' * `fz_step_placeholders()`: blanks values that mean "unknown", compared
#'   after trimming and ignoring case.
#' * `fz_step_trim()`, `fz_step_collapse_spaces()`: remove outer whitespace;
#'   turn every run of whitespace into one space.
#' * `fz_step_lowercase()`, `fz_step_uppercase()`.
#' * `fz_step_letters_and_digits()`: removes everything else, spaces included.
#' * `fz_step_phone_digits()`: keeps a phone number's digits, turning the
#'   international form for `country_code` into the national one.
#' * `fz_step_remove_accents()`: `é` becomes `e`.
#' * `fz_step_comma_name_order()`: `Family, Given Middle` as `Given Middle Family`.
#' * `fz_step_read_date()`: reads common date formats as `YYYY-MM-DD`; a value
#'   that can't be read becomes blank. `day_first` settles `05/03/2023`.
#' * `fz_step_replace_words()`, `fz_step_map_values()`: swap whole words, or
#'   whole values, for others.
#' * `fz_step_remove_words()`: removes these whole words wherever they are.
#' * `fz_step_remove_trailing_words()`: removes them from the end, again and
#'   again, but never the first word.
#' * `fz_step_punctuation()`: removes apostrophes and turns other punctuation
#'   and symbols into spaces.
#' * `fz_step_replace()`: replaces every occurrence of `find`, a regular
#'   expression when `regex = TRUE`.
#' * `fz_step_read_coordinates()`: reads a point as two numbers, written
#'   `north east`: latitude and longitude, or with `projected` Y and X in
#'   metres. The source gives latitude (or X) first unless `reversed`.
#' * `fz_step_read_area_code()`: reads an administrative code as its levels:
#'   from one code cut into levels of `widths` characters, or with no widths
#'   from a column per level.
#'
#' @param enabled Whether the step runs.
#' @param values,words Character vectors of words or values.
#' @param map,replacements A named character vector, `c(from = "to")`.
#' @param country_code,trunk_prefix The international dialling code and the
#'   national trunk prefix.
#' @param day_first Whether `05/03/2023` is the 5th of March.
#' @param find,with,regex What to replace, with what, and whether `find` is
#'   a regular expression.
#' @param projected,reversed How a point is written.
#' @param widths The characters in each level of an area code.
#' @return A `fuzzle_step`.
#' @name fz_step
#' @examples
#' fz_field("sex", "categorical", a = "sex", cleaning = list(
#'   fz_step_trim(),
#'   fz_step_lowercase(),
#'   fz_step_map_values(c(m = "male", f = "female"))
#' ))
NULL

step <- function(name, enabled, ...) {
  structure(c(list(enabled = isTRUE(enabled), step = name), list(...)), class = "fuzzle_step")
}

value_maps <- function(map) {
  unname(Map(function(from, to) list(from = from, to = to), names(map), unname(map)))
}

#' @rdname fz_step
#' @export
fz_step_placeholders <- function(values = PLACEHOLDERS, enabled = TRUE) {
  step("placeholders", enabled, values = as.list(values))
}
#' @rdname fz_step
#' @export
fz_step_trim <- function(enabled = TRUE) step("trim", enabled)
#' @rdname fz_step
#' @export
fz_step_collapse_spaces <- function(enabled = TRUE) step("collapseSpaces", enabled)
#' @rdname fz_step
#' @export
fz_step_lowercase <- function(enabled = TRUE) step("lowercase", enabled)
#' @rdname fz_step
#' @export
fz_step_uppercase <- function(enabled = TRUE) step("uppercase", enabled)
#' @rdname fz_step
#' @export
fz_step_letters_and_digits <- function(enabled = TRUE) step("lettersAndDigits", enabled)
#' @rdname fz_step
#' @export
fz_step_phone_digits <- function(country_code = "44", trunk_prefix = "0", enabled = TRUE) {
  step("phoneDigits", enabled, country_code = as.character(country_code), trunk_prefix = as.character(trunk_prefix))
}
#' @rdname fz_step
#' @export
fz_step_remove_accents <- function(enabled = TRUE) step("removeAccents", enabled)
#' @rdname fz_step
#' @export
fz_step_comma_name_order <- function(enabled = TRUE) step("commaNameOrder", enabled)
#' @rdname fz_step
#' @export
fz_step_read_date <- function(day_first = TRUE, enabled = TRUE) step("readDate", enabled, day_first = day_first)
#' @rdname fz_step
#' @export
fz_step_replace_words <- function(replacements, enabled = TRUE) {
  step("replaceWords", enabled, words = value_maps(replacements))
}
#' @rdname fz_step
#' @export
fz_step_remove_words <- function(words, enabled = TRUE) step("removeWords", enabled, words = as.list(words))
#' @rdname fz_step
#' @export
fz_step_remove_trailing_words <- function(words, enabled = TRUE) {
  step("removeTrailingWords", enabled, words = as.list(words))
}
#' @rdname fz_step
#' @export
fz_step_punctuation <- function(enabled = TRUE) step("punctuation", enabled)
#' @rdname fz_step
#' @export
fz_step_replace <- function(find, with, regex = FALSE, enabled = TRUE) {
  step("replace", enabled, find = find, with = with, regex = regex)
}
#' @rdname fz_step
#' @export
fz_step_read_coordinates <- function(projected = FALSE, reversed = FALSE, enabled = TRUE) {
  step("readCoordinates", enabled, projected = projected, reversed = reversed)
}
#' @rdname fz_step
#' @export
fz_step_read_area_code <- function(widths = integer(), enabled = TRUE) {
  step("readAreaCode", enabled, widths = as.list(as.integer(widths)))
}
#' @rdname fz_step
#' @export
fz_step_map_values <- function(map, enabled = TRUE) step("mapValues", enabled, values = value_maps(map))

#' @export
print.fuzzle_step <- function(x, ...) {
  settings <- x[setdiff(names(x), c("enabled", "step"))]
  cat(sprintf("<fuzzle step> %s%s%s\n", x$step, if (!x$enabled) " (off)" else "",
    if (length(settings)) paste0(": ", to_json(settings)) else ""))
  invisible(x)
}

unclass_steps <- function(steps) {
  if (inherits(steps, "fuzzle_step")) steps <- list(steps)
  lapply(steps, unclass)
}

#' The default Cleaning of a Field type
#'
#' The steps a new Field of `type` starts with, as in the app.
#'
#' @inheritParams fz_field
#' @return A list of `fuzzle_step`s.
#' @export
#' @examples
#' fz_default_cleaning("person_name")
fz_default_cleaning <- function(type) {
  type <- field_type(type)
  placeholders <- fz_step_placeholders()
  words <- function(map) value_maps(map)
  switch(type,
    id = , postcode = list(placeholders, fz_step_uppercase(), fz_step_letters_and_digits()),
    areaCode = list(placeholders, fz_step_read_area_code()),
    age = list(placeholders, fz_step_trim()),
    coordinates = list(fz_step_read_coordinates()),
    date = list(fz_step_placeholders(c(PLACEHOLDERS, PLACEHOLDER_DATES)), fz_step_trim(), fz_step_read_date()),
    personName = list(
      placeholders, fz_step_trim(), fz_step_collapse_spaces(), fz_step_lowercase(),
      fz_step_remove_accents(), fz_step_comma_name_order(), fz_step_punctuation(),
      fz_step_remove_words(TITLES), fz_step_remove_trailing_words(NAME_SUFFIXES)
    ),
    address = list(
      placeholders, fz_step_trim(), fz_step_collapse_spaces(), fz_step_lowercase(),
      fz_step_remove_accents(), fz_step_punctuation(), fz_step_replace_words(ADDRESS_WORDS)
    ),
    email = list(placeholders, fz_step_trim(), fz_step_lowercase()),
    organisationName = list(
      placeholders, fz_step_trim(), fz_step_collapse_spaces(), fz_step_lowercase(),
      fz_step_remove_accents(), fz_step_punctuation(), fz_step_replace_words(ORGANISATION_ABBREVIATIONS),
      fz_step_remove_words(STOP_WORDS), fz_step_remove_trailing_words(LEGAL_SUFFIXES)
    ),
    categorical = list(
      placeholders, fz_step_trim(), fz_step_collapse_spaces(), fz_step_lowercase(), fz_step_remove_accents()
    ),
    phone = list(placeholders, fz_step_phone_digits()),
    list(
      placeholders, fz_step_trim(), fz_step_collapse_spaces(), fz_step_lowercase(),
      fz_step_remove_accents(), fz_step_punctuation()
    )
  )
}

# Fails with INVALID_PATTERN if a regular expression won't compile, or
# UNKNOWN_CLEANING_STEP for a step the app lacks.
check_step <- function(p, step) {
  if (identical(step$step, "replace") && isTRUE(step$regex)) {
    tryCatch(DBI::dbGetQuery(p$con, "SELECT regexp_matches('', ?)", params = list(step$find)),
      error = function(e) fz_abort("INVALID_PATTERN", sprintf("'%s' is not a valid regular expression.", step$find)))
  }
  step_sql(step, "value") # fails with UNKNOWN_CLEANING_STEP
}

# --- SQL -------------------------------------------------------------------

# The SQL applying `step` to `value`.
step_sql <- function(step, value) {
  chr <- function(x) as.character(unlist(x))
  cases <- function(maps) paste(vapply(maps, function(m) {
    sprintf("WHEN %s THEN %s", sql_string(m$from), sql_string(m$to))
  }, ""), collapse = " ")
  switch(step$step,
    placeholders = sprintf("CASE WHEN list_contains(%s, upper(trim(%s))) THEN NULL ELSE %s END",
      sql_list(toupper(trimws(chr(step$values)))), value, value),
    trim = sprintf("regexp_replace(%s, '^\\s+|\\s+$', '', 'g')", value),
    collapseSpaces = sprintf("regexp_replace(%s, '\\s+', ' ', 'g')", value),
    phoneDigits = {
      # "+44 (0)20 ..." carries the trunk prefix in brackets; drop it first.
      no_bracketed_zero <- sprintf("regexp_replace(%s, '\\(0\\)', '', 'g')", value)
      plus_as_zeros <- sprintf("regexp_replace(%s, '^\\s*\\+', '00')", no_bracketed_zero)
      digits <- sprintf("regexp_replace(%s, '[^0-9]+', '', 'g')", plus_as_zeros)
      sprintf("CASE WHEN starts_with(%s, %s)\n                     THEN %s || substr(%s, %d) ELSE %s END",
        digits, sql_string(paste0("00", step$country_code)), sql_string(step$trunk_prefix), digits,
        nchar(step$country_code, type = "bytes") + 3L, digits)
    },
    replaceWords = if (length(step$words) == 0) value else sprintf(
      "array_to_string(list_transform(string_split(%s, ' '), lambda w: CASE w %s ELSE w END), ' ')",
      value, cases(step$words)),
    removeWords = sprintf(
      "array_to_string(list_filter(string_split(%s, ' '), lambda w: NOT list_contains(%s, w)), ' ')",
      value, sql_list(chr(step$words))),
    removeTrailingWords = if (length(step$words) == 0) value else sprintf(
      "regexp_replace(%s, %s, '')", value,
      sql_string(sprintf("(\\s+(%s))+$", paste(regex_escape(chr(step$words)), collapse = "|")))),
    readDate = read_date_sql(value, isTRUE(step$day_first)),
    commaNameOrder = sprintf("regexp_replace(%s, '^\\s*([^,]+?)\\s*,\\s*(.+)$', '\\2 \\1')", value),
    lowercase = sprintf("lower(%s)", value),
    uppercase = sprintf("upper(%s)", value),
    lettersAndDigits = sprintf("regexp_replace(%s, '[^\\pL\\pN]+', '', 'g')", value),
    removeAccents = {
      # `strip_accents` leaves letters that are not a base letter with an
      # accent, so those are folded by hand.
      ligatures <- c("\u00df" = "ss", "\u00e6" = "ae", "\u00c6" = "AE", "\u0153" = "oe",
        "\u0152" = "OE", "\u00fe" = "th", "\u00de" = "TH")
      sql <- sprintf("strip_accents(%s)", value)
      for (from in names(ligatures)) sql <- sprintf("replace(%s, '%s', '%s')", sql, from, ligatures[[from]])
      sprintf("translate(%s, '%s', 'oOlLdDdDi')", sql,
        "\u00f8\u00d8\u0142\u0141\u0111\u0110\u00f0\u00d0\u0131")
    },
    punctuation = {
      no_apostrophes <- sprintf("regexp_replace(%s, '[''\u2019`]', '', 'g')", value)
      spaced <- sprintf("regexp_replace(%s, '[\\pP\\pS]+', ' ', 'g')", no_apostrophes)
      sprintf("trim(regexp_replace(%s, '\\s+', ' ', 'g'))", spaced)
    },
    replace = if (isTRUE(step$regex)) {
      sprintf("regexp_replace(%s, %s, %s, 'g')", value, sql_string(step$find), sql_string(step$with))
    } else {
      sprintf("replace(%s, %s, %s)", value, sql_string(step$find), sql_string(step$with))
    },
    readCoordinates = read_coordinates_sql(value, isTRUE(step$projected), isTRUE(step$reversed)),
    readAreaCode = read_area_code_sql(value, as.integer(unlist(step$widths))),
    mapValues = if (length(step$values) == 0) value else
      sprintf("CASE %s %s ELSE %s END", value, cases(step$values), value),
    fz_abort("UNKNOWN_CLEANING_STEP", sprintf("Unknown Cleaning step '%s'.", step$step))
  )
}

read_area_code_sql <- function(value, widths) {
  upper <- sprintf("upper(trim(%s))", value)
  levels <- if (length(widths) == 0) {
    sprintf("regexp_replace(%s, '\\s+', ' ', 'g')", upper)
  } else {
    code <- sprintf("regexp_replace(%s, '\\s+', '', 'g')", upper)
    starts <- cumsum(c(1L, widths))
    parts <- sprintf("substr(%s, %d, %d)", code, starts[seq_along(widths)], widths)
    sprintf("CASE WHEN length(%s) = %d THEN concat_ws(' ', %s) END", code, sum(widths), paste(parts, collapse = ", "))
  }
  # A code of only zeros says nothing about where.
  sprintf("list_transform([%s], lambda l: CASE WHEN NOT regexp_full_match(l, '[0 ]*') THEN l END)[1]", levels)
}

read_coordinates_sql <- function(value, projected, reversed) {
  # The source's first number is latitude, or X, unless reversed.
  first <- projected == reversed
  north <- if (first) "n[1]" else "n[2]"
  east <- if (first) "n[2]" else "n[1]"
  in_range <- if (projected) "TRUE" else sprintf("abs(%s) <= 90 AND abs(%s) <= 180", north, east)
  format <- if (projected) "%.2f %.2f" else "%.6f %.6f"
  # The numbers are worked out once, as a list `n`, by mapping over a list of one.
  sprintf("list_transform(
            [list_transform(regexp_split_to_array(trim(%s), '[\\s,;]+'), lambda t: TRY_CAST(t AS DOUBLE))],
            lambda n: CASE WHEN len(n) = 2 AND n[1] IS NOT NULL AND n[2] IS NOT NULL
                AND NOT (n[1] = 0 AND n[2] = 0) AND %s
                THEN printf('%s', %s, %s) END
        )[1]", value, in_range, format, north, east)
}

read_date_sql <- function(value, day_first) {
  dm <- if (day_first) c("%d/%m", "%d-%m", "%d.%m") else c("%m/%d", "%m-%d", "%m.%d")
  four_digit <- c("%Y-%m-%d", paste0(dm[1], "/%Y"), paste0(dm[2], "-%Y"), paste0(dm[3], ".%Y"),
    "%d %b %Y", "%d %B %Y", "%Y%m%d")
  two_digit <- c(paste0(dm[1], "/%y"), paste0(dm[2], "-%y"), paste0(dm[3], ".%y"))
  # DuckDB reads two-digit years 69-99 as 19xx and 00-68 as 20xx. Fuzzle
  # reads them as 20xx up to this year and 19xx after it.
  short <- sprintf("try_strptime(%s, %s)", value, sql_list(two_digit))
  this_year <- as.integer(format(Sys.time(), "%Y", tz = "UTC"))
  short_year <- sprintf("CASE WHEN year(%s) > %d THEN %s - INTERVAL 100 YEAR ELSE %s END",
    short, this_year, short, short)
  long <- sprintf("try_strptime(%s, %s)", value, sql_list(four_digit))
  sprintf("strftime(CASE WHEN regexp_full_match(%s, '\\d{1,2}[/.-]\\d{1,2}[/.-]\\d{2}')
             THEN %s ELSE %s END, '%%Y-%%m-%%d')", value, short_year, long)
}

# `word` as a regular expression matching only itself.
regex_escape <- function(words) {
  vapply(words, function(word) {
    chars <- strsplit(word, "")[[1]]
    paste0(ifelse(grepl("^[[:alnum:]]$", chars, perl = TRUE), chars, paste0("\\", chars)), collapse = "")
  }, "", USE.NAMES = FALSE)
}

part_names <- function(type) {
  switch(type,
    date = c("year", "month", "day"),
    personName = c("given", "middle", "family"),
    address = c("house_number", "postcode"),
    coordinates = c("north", "east"),
    character()
  )
}

# SQL for each part, from the cleaned value `cleaned`, named by part.
part_sql <- function(type, cleaned) {
  switch(type,
    # A read date is always YYYY-MM-DD.
    date = c(year = sprintf("substr(%s, 1, 4)", cleaned), month = sprintf("substr(%s, 6, 2)", cleaned),
      day = sprintf("substr(%s, 9, 2)", cleaned)),
    # Given is the first word, family the last, middle any between.
    personName = {
      words <- sprintf("string_split(%s, ' ')", cleaned)
      c(given = sprintf("%s[1]", words),
        middle = sprintf("CASE WHEN len(%s) > 2 THEN array_to_string(%s[2:len(%s) - 1], ' ') END", words, words, words),
        family = sprintf("CASE WHEN len(%s) > 1 THEN %s[-1] END", words, words))
    },
    address = {
      uk <- sql_string(UK_POSTCODE)
      us <- sql_string(US_ZIP)
      units <- sql_string(UNIT_NUMBER)
      postcode <- sprintf("coalesce(nullif(upper(regexp_replace(regexp_extract(%s, %s), ' ', '')), ''), nullif(regexp_extract(%s, %s, 1), ''))",
        cleaned, uk, cleaned, us)
      # The first number left once unit numbers and the postcode are taken out.
      rest <- sprintf("regexp_replace(regexp_replace(regexp_replace(%s, %s, ' ', 'g'), %s, ' '), %s, ' ')", cleaned, units, uk, us)
      c(house_number = sprintf("nullif(regexp_extract(%s, '\\b([0-9]+[a-z]?)\\b', 1), '')", rest),
        postcode = postcode)
    },
    # Read coordinates are always `north east`.
    coordinates = c(north = sprintf("split_part(%s, ' ', 1)", cleaned), east = sprintf("split_part(%s, ' ', 2)", cleaned)),
    character()
  )
}

# A `WITH cleaned_values (record_id, raw, cleaned, part_<name>...)` clause.
cleaned_values_sql <- function(dataset, source, field) {
  source <- as.character(unlist(source))
  raw <- if (length(source) == 0) "NULL::VARCHAR" else
    sprintf("nullif(concat_ws(' ', %s), '')", paste(sprintf("CAST(%s AS VARCHAR)", sql_identifier(source)), collapse = ", "))
  cleaned <- "raw"
  for (s in field$cleaning) if (isTRUE(s$enabled)) cleaned <- step_sql(s, cleaned)
  parts <- part_sql(field$fieldType, "cleaned")
  sprintf("WITH sources AS (SELECT record_id, %s AS raw FROM %s),
         cleaned_only AS (SELECT record_id, raw, nullif(%s, '') AS cleaned FROM sources),
         cleaned_values AS (SELECT *%s FROM cleaned_only)",
    raw, raw_table(dataset), cleaned, if (length(parts)) paste0(", ", parts, " AS part_", names(parts), collapse = "") else "")
}

# The columns a cleaned table holds for `field`: its value, then each part.
clean_columns <- function(field) {
  parts <- part_names(field$fieldType)
  c(sprintf("cleaned AS %s", sql_identifier(field$name)),
    if (length(parts)) sprintf("part_%s AS %s", parts, sql_identifier(paste0(field$name, "__", parts))))
}

clean_table <- function(id) sprintf("ds_%d_clean", as.integer(id))

# --- Applying ----------------------------------------------------------------

#' Apply Cleaning
#'
#' Cleans every Field on every side of the Mapping and stores the result,
#' ready for matching. If it fails or is interrupted, the previously applied
#' Cleaning stays as it was. `fz_cleaning_status()` says whether the stored
#' values match the current Mapping, and `fz_field_cleaning()` says so per
#' Field.
#'
#' @inheritParams fz_close_project
#' @return `fz_apply_cleaning()`: `p`, invisibly. `fz_cleaning_status()`: one
#'   of `"not_applied"`, `"up_to_date"` or `"out_of_date"`.
#'   `fz_field_cleaning()`: a data frame of `field` and `status`.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @examples
#' fz_apply_cleaning(p)
#' fz_cleaning_status(p)
#' fz_field_cleaning(p)
#' fz_close_project(p)
fz_apply_cleaning <- function(p) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  datasets <- dataset_ids(mapping$datasets)
  json <- query_value(p$con, "SELECT mapping FROM mapping")
  stages <- list()
  in_transaction(p, {
    old <- DBI::dbGetQuery(p$con, "SELECT table_name FROM duckdb_tables()
      WHERE schema_name = 'main' AND table_name LIKE 'ds\\_%\\_clean' ESCAPE '\\'")$table_name
    for (table in old) DBI::dbExecute(p$con, sprintf("DROP TABLE %s", table))
    for (index in seq_along(datasets)) {
      dataset <- datasets[index]
      selects <- vapply(mapping$fields, function(field) {
        sprintf("(%s SELECT record_id, %s FROM cleaned_values)",
          cleaned_values_sql(dataset, columns_in(mapping, field, dataset), field), paste(clean_columns(field), collapse = ", "))
      }, "")
      joins <- sprintf(" LEFT JOIN %s f%d ON f%d.record_id = r.record_id", selects, seq_along(selects), seq_along(selects))
      columns <- sprintf(", f%d.* EXCLUDE (record_id)", seq_along(selects))
      started <- proc.time()[["elapsed"]]
      DBI::dbExecute(p$con, sprintf("CREATE TABLE %s AS SELECT r.record_id%s FROM %s r%s ORDER BY r.record_id",
        clean_table(dataset), paste(columns, collapse = ""), raw_table(dataset), paste(joins, collapse = "")))
      rows <- query_value(p$con, sprintf("SELECT count(*) FROM %s", clean_table(dataset)))
      side <- switch(mapping$datasets$mode, link = c(" (A)", " (B)")[index], panel = sprintf(" (Wave %d)", index), "")
      stages[[index]] <- list(name = sprintf("Clean %d Fields%s", length(selects), side), rows = rows,
        ms = round((proc.time()[["elapsed"]] - started) * 1000))
      fz_message(sprintf("Cleaned %s records%s.", format(rows, big.mark = ","), side))
    }
    DBI::dbExecute(p$con, "DELETE FROM cleaning_applied")
    DBI::dbExecute(p$con, "INSERT INTO cleaning_applied (mapping) VALUES (?)", params = list(json))
    save_stage_report(p, "cleaning", stages)
  })
  invisible(p)
}

# What each Stage of the last run of `kind` did, for the app's stage report.
save_stage_report <- function(p, kind, stages) {
  DBI::dbExecute(p$con, "DELETE FROM run_stages WHERE kind = ?", params = list(kind))
  for (i in seq_along(stages)) {
    DBI::dbExecute(p$con, "INSERT INTO run_stages (kind, position, name, reused, rows, ms) VALUES (?, ?, ?, ?, ?, ?)",
      params = list(kind, i - 1L, stages[[i]]$name, isTRUE(stages[[i]]$reused), stages[[i]]$rows, stages[[i]]$ms))
  }
}

applied_mapping <- function(p) {
  json <- query_value(p$con, "SELECT mapping FROM cleaning_applied")
  if (is.na(json)) NULL else from_json(json)
}

# A Mapping as Cleaning sees it: no Household columns, which no Cleaning reads.
for_cleaning <- function(mapping) {
  mapping$fields <- lapply(mapping$fields, unclass)
  if (identical(mapping$datasets$mode, "panel")) {
    mapping$datasets$waves <- lapply(mapping$datasets$waves, function(w) w[names(w) != "householdColumn"])
  }
  mapping
}

cleaned_tables_exist <- function(p, applied) {
  all(vapply(dataset_ids(applied$datasets), function(id) DBI::dbExistsTable(p$con, clean_table(id)), TRUE))
}

#' @rdname fz_apply_cleaning
#' @export
fz_cleaning_status <- function(p) {
  check_project(p)
  applied <- applied_mapping(p)
  if (is.null(applied)) return("not_applied")
  current <- fz_mapping(p)
  if (!is.null(current) && identical(for_cleaning(current), for_cleaning(applied)) && cleaned_tables_exist(p, applied)) {
    "up_to_date"
  } else {
    "out_of_date"
  }
}

#' @rdname fz_apply_cleaning
#' @export
fz_field_cleaning <- function(p) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) return(data.frame(field = character(), status = character()))
  applied <- applied_mapping(p)
  current <- !is.null(applied) && identical(applied$datasets, mapping$datasets) && cleaned_tables_exist(p, applied)
  status <- vapply(mapping$fields, function(field) {
    before <- Filter(function(f) f$name == field$name, applied$fields)
    if (length(before) == 0) "not_applied"
    else if (current && identical(before[[1]], unclass(field))) "up_to_date"
    else "out_of_date"
  }, "")
  data.frame(field = vapply(mapping$fields, `[[`, "", "name"), status = status)
}

#' Preview Cleaning, and the cleaned Records
#'
#' `fz_preview_cleaning()` shows what the saved Mapping's Cleaning does to one
#' Field of one Dataset: the first Records, or with `changed_only` the first
#' changed ones, with counts over the whole Dataset. `fz_cleaned_records()`
#' returns the cleaned values the last applied Cleaning stored.
#'
#' @inheritParams fz_close_project
#' @param field The Field's name.
#' @param side `"a"` or `"b"`: which Dataset of the Mapping. In a Panel, the
#'   name or id of a Wave's Dataset.
#' @param changed_only Whether to show only Records whose value changed.
#' @param n The most Records to return.
#' @return `fz_preview_cleaning()`: a list with `rows` (a data frame of
#'   `record_id`, `raw`, `cleaned` and any parts), `changed` (Records whose
#'   cleaned value differs from the raw one) and `blanked` (Records with a
#'   raw value Cleaning turned blank). `fz_cleaned_records()`: a data frame of
#'   `record_id`, each Field and each part (`<field>__<part>`).
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @examples
#' fz_preview_cleaning(p, "dob", side = "a")$rows
#' fz_apply_cleaning(p)
#' fz_cleaned_records(p, side = "b", n = 3)
#' fz_close_project(p)
fz_preview_cleaning <- function(p, field, side = "a", changed_only = FALSE, n = PREVIEW_RECORDS) {
  check_project(p)
  mapping <- fz_mapping(p)
  found <- Filter(function(f) f$name == field, mapping$fields)
  if (length(found) == 0) fz_abort("FIELD_NOT_FOUND", sprintf("No Field '%s' in the Mapping.", field))
  field <- found[[1]]
  id <- side_dataset(p, mapping, side)
  values <- cleaned_values_sql(id, columns_in(mapping, field, id), field)
  parts <- part_names(field$fieldType)
  rows <- DBI::dbGetQuery(p$con, sprintf(
    "%s SELECT record_id, raw, cleaned%s FROM cleaned_values %s ORDER BY record_id LIMIT %d",
    values, if (length(parts)) paste0(", part_", parts, collapse = "") else "",
    if (changed_only) "WHERE cleaned IS DISTINCT FROM raw" else "", as.integer(n)))
  names(rows) <- sub("^part_", "", names(rows))
  counts <- DBI::dbGetQuery(p$con, sprintf("%s SELECT
      count(*) FILTER (WHERE cleaned IS DISTINCT FROM raw) AS changed,
      count(*) FILTER (WHERE trim(raw) <> '' AND cleaned IS NULL) AS blanked
    FROM cleaned_values", values))
  list(rows = rows, changed = counts$changed, blanked = counts$blanked)
}

#' @rdname fz_preview_cleaning
#' @export
fz_cleaned_records <- function(p, side = "a", n = Inf) {
  check_project(p)
  applied <- applied_mapping(p)
  if (is.null(applied)) fz_abort("CLEANING_NOT_APPLIED", "Apply Cleaning with fz_apply_cleaning() first.")
  table <- clean_table(side_dataset(p, applied, side))
  limit <- if (is.finite(n)) sprintf(" LIMIT %d", as.integer(n)) else ""
  DBI::dbGetQuery(p$con, sprintf("SELECT * FROM %s ORDER BY record_id%s", table, limit))
}

# The id of the Dataset `side` names in `mapping`.
side_dataset <- function(p, mapping, side) {
  if (identical(mapping$datasets$mode, "panel")) {
    id <- as.numeric(dataset_id(p, side))
    if (!id %in% dataset_ids(mapping$datasets)) fz_abort("DATASET_NOT_FOUND", sprintf("Dataset '%s' is not a Wave of the Panel.", side))
    return(id)
  }
  side <- match.arg(tolower(side), c("a", "b"))
  if (side == "b" && mapping$datasets$mode != "link") {
    fz_abort("DATASET_NOT_FOUND", "Deduplicating has no Dataset B.")
  }
  mapping_ids(mapping$datasets)[if (side == "a") 1L else 2L]
}
