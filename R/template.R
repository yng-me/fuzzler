# Templates: a Mapping's Fields and Cleaning, its rules and matching
# settings saved as JSON, to reuse on new data (as the engine's template.rs).

# The newest Template format this package reads. A Panel's is written as 2,
# others as 1.
TEMPLATE_VERSION <- 2L
TEMPLATE_MODES <- c("dedupe", "link", "panel")
# What `missing` names when a Wave lacks the Household column.
HOUSEHOLD_COLUMN <- "Household column"

#' Templates: reuse a setup on new data
#'
#' `fz_save_template()` writes the Mapping's Fields and Cleaning, the Exact
#' rules, and the fuzzy and matching settings to a JSON file the Fuzzle app
#' reads too. It names source columns but holds no Dataset IDs, paths or data
#' values. A Panel's Fields each keep the columns most of its Waves read, the
#' earliest Wave's on a tie, as one set for every Wave.
#'
#' `fz_load_template()` replaces the Mapping's Fields, the Exact rules and the
#' settings with a Template's, keeping the chosen Datasets. Each source
#' column is found in its Dataset ignoring case; a Field whose columns are not
#' all there is left without a source and listed in `missing`. A Panel's
#' Template fills both sides of a Link from its one set; any Template fills
#' each Wave of a Panel from its A columns. A Template without fuzzy or
#' matching settings leaves the project's own.
#'
#' @inheritParams fz_close_project
#' @param path The Template file.
#' @return `fz_save_template()`: `p`, invisibly. `fz_load_template()`: a list
#'   of `mapping`, the Mapping as saved, and `missing`, a data frame of the
#'   sources it could not fill: `field`, `side` (`"a"` for every Wave of a
#'   Panel), `wave` (in a Panel, the Wave's Dataset ID) and `columns` (a list
#'   of the Template's columns).
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' template <- tempfile(fileext = ".json")
#' fz_save_template(p, template)
#'
#' q <- fz_create_project(tempfile(fileext = ".fuzzle"))
#' fz_import_csv(q, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
#' fz_import_csv(q, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
#' fz_choose_datasets(q, "clinic", "registry")
#' fz_load_template(q, template)
#' fz_close_project(q)
#' fz_close_project(p)
fz_save_template <- function(p, path) {
  check_project(p)
  mapping <- fz_mapping(p)
  if (is.null(mapping)) fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  mode <- mapping$datasets$mode
  fields <- lapply(mapping$fields, unclass)
  household <- NULL
  if (mode == "panel") {
    waves <- mapping$datasets$waves
    fields <- lapply(fields, function(f) {
      read <- lapply(waves, function(w) columns_in(mapping, f, w$dataset))
      f$sourceA <- most_named(read[lengths(read) > 0])
      f$sourceB <- list()
      f
    })
    household <- most_named(Filter(Negate(is.null), lapply(waves, `[[`, "householdColumn")))
  }
  stored <- function(sql, otherwise) {
    json <- query_value(p$con, sql)
    if (is.na(json)) otherwise else json
  }
  json <- sprintf("{\"fuzzleTemplate\":%d,\"mode\":\"%s\",\"fields\":%s,\"exactRules\":%s,\"fuzzySettings\":%s,\"matchSettings\":%s%s}",
    if (mode == "panel") 2L else 1L, mode, to_json(fields),
    stored("SELECT rules FROM exact_rules", "[]"),
    stored("SELECT settings FROM fuzzy_settings", "null"),
    stored("SELECT settings FROM match_settings", "{\"commonValueLimit\":1000,\"largeGroupSize\":10}"),
    if (is.null(household)) "" else paste0(",\"householdColumn\":", to_json(household)))
  # writeBin, not writeLines: text mode writes \r\n on Windows
  writeBin(charToRaw(serde_pretty(json)), path)
  invisible(p)
}

#' @rdname fz_save_template
#' @export
fz_load_template <- function(p, path) {
  check_project(p)
  current <- fz_mapping(p)
  if (is.null(current)) fz_abort("NO_MAPPING", "Choose the datasets to match with fz_choose_datasets() first.")
  template <- read_template(path)
  fields <- lapply(template$fields, unclass)
  missing <- list()
  miss <- function(field, side, wave, columns) {
    missing[[length(missing) + 1]] <<- list(field = field, side = side, wave = wave, columns = as.character(unlist(columns)))
  }
  # Each wanted column in the Dataset's own spelling, if it has them all.
  find <- function(dataset, wanted) {
    columns <- column_names(p, dataset)
    hit <- columns[match(tolower(unlist(wanted)), tolower(columns))]
    if (length(hit) == 0 || anyNA(hit)) NULL else as.list(hit)
  }
  if (current$datasets$mode == "panel") {
    waves <- lapply(current$datasets$waves, function(wave) {
      wave$sources <- list()
      for (f in fields) {
        found <- find(wave$dataset, f$sourceA)
        if (is.null(found)) miss(f$name, "a", wave$dataset, f$sourceA)
        wave$sources[f$name] <- list(found %||% list())
      }
      if (!is.null(template$householdColumn)) {
        found <- find(wave$dataset, template$householdColumn)
        if (is.null(found)) miss(HOUSEHOLD_COLUMN, "a", wave$dataset, template$householdColumn)
        wave$householdColumn <- found[[1]]
      }
      wave
    })
    fields <- lapply(fields, function(f) {
      f$sourceB <- list()
      f
    })
    datasets <- list(mode = "panel", waves = waves)
  } else {
    ids <- mapping_ids(current$datasets)
    fields <- lapply(fields, function(f) {
      filled <- list(sourceA = list(), sourceB = list())
      for (i in seq_along(ids)) {
        source <- c("sourceA", "sourceB")[i]
        # A Panel's one set is for every Dataset.
        wanted <- if (template$mode == "panel") f$sourceA else f[[source]]
        found <- find(ids[i], wanted)
        if (is.null(found)) miss(f$name, c("a", "b")[i], NA_real_, wanted) else filled[[source]] <- found
      }
      f$sourceA <- filled$sourceA
      f$sourceB <- filled$sourceB
      f
    })
    datasets <- current$datasets
  }
  store_mapping(p, list(datasets = datasets, fields = fields), rules = template$exactRules %||% list(),
    fuzzy = template$fuzzySettings %||% stored_fuzzy(p))
  if (!is.null(template$matchSettings)) {
    in_transaction(p, {
      DBI::dbExecute(p$con, "DELETE FROM match_settings")
      DBI::dbExecute(p$con, "INSERT INTO match_settings (settings) VALUES (?)", params = list(to_json(template$matchSettings)))
    })
  }
  list(mapping = fz_mapping(p), missing = data.frame(
    field = vapply(missing, `[[`, "", "field"),
    side = vapply(missing, `[[`, "", "side"),
    wave = vapply(missing, function(m) as.numeric(m$wave), 0),
    columns = I(lapply(missing, `[[`, "columns"))))
}

# The value of `named` that occurs most often, the first on a tie; NULL when
# there is none.
most_named <- function(named) {
  if (length(named) == 0) return(NULL)
  counts <- vapply(named, function(x) sum(vapply(named, identical, TRUE, x)), 0)
  named[[which.max(counts)]]
}

# A Template read from `path`, its version checked before the rest so a newer
# format is reported as too new rather than as not a Template.
read_template <- function(path) {
  not_a_template <- function(...) fz_abort("NOT_A_TEMPLATE", "This file is not a Fuzzle Template.")
  template <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = not_a_template)
  version <- if (is.list(template)) template$fuzzleTemplate
  if (!is.numeric(version) || length(version) != 1) not_a_template()
  if (version > TEMPLATE_VERSION) {
    fz_abort("TEMPLATE_TOO_NEW", "This Template was made by a newer Fuzzle; update fuzzler to load it.")
  }
  fields_ok <- is.list(template$fields) && all(vapply(template$fields, function(f) {
    is.character(f$name) && is.character(f$fieldType)
  }, TRUE))
  if (!identical(template$mode %in% TEMPLATE_MODES, TRUE) || !fields_ok) not_a_template()
  template
}

# Compact JSON laid out as serde_json's to_string_pretty writes it: two-space
# indents, an item a line, and empty arrays and objects kept as `[]` and `{}`.
serde_pretty <- function(json) {
  ch <- strsplit(json, "", fixed = TRUE)[[1]]
  out <- ch
  depth <- 0L
  in_string <- FALSE
  escaped <- FALSE
  line <- function(d) paste0("\n", strrep("  ", d))
  for (i in seq_along(ch)) {
    c <- ch[i]
    if (in_string) {
      if (escaped) escaped <- FALSE else if (c == "\\") escaped <- TRUE else if (c == "\"") in_string <- FALSE
      next
    }
    if (c == "\"") {
      in_string <- TRUE
    } else if (c %in% c("{", "[")) {
      if (!ch[i + 1] %in% c("}", "]")) {
        depth <- depth + 1L
        out[i] <- paste0(c, line(depth))
      }
    } else if (c %in% c("}", "]")) {
      if (!ch[i - 1] %in% c("{", "[")) {
        depth <- depth - 1L
        out[i] <- paste0(line(depth), c)
      }
    } else if (c == ",") {
      out[i] <- paste0(",", line(depth))
    } else if (c == ":") {
      out[i] <- ": "
    }
  }
  paste(out, collapse = "")
}
