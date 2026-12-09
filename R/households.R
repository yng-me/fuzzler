# Households: the Records of a Wave sharing a Household column, followed
# across a Panel's Waves through their members (as the engine's
# households.rs, ADR 0014).

#' Households
#'
#' A Wave's Household column (set with [fz_wave()]) groups its Records into
#' Households; a blank value is a Household of one, and values are compared
#' trimmed. A Panel run follows each Household to later Waves through the
#' Panel members it shares with them, and gives it a Household ID (`H000001`
#' and on) it keeps across runs. `fz_wave_households()` counts each Wave's
#' Households from the saved Mapping, `fz_household_ids()` gives every Record
#' its Household ID from the last run, and `fz_household_events()` lists
#' what happened to each Household: `"new"`, `"split"` (first seen with
#' members of `other`, which another Household carried on), `"merged"` (its
#' members went into `other`) and `"ended"`.
#'
#' @inheritParams fz_close_project
#' @return Data frames. `fz_wave_households()`: `dataset`, `households`,
#'   `records` and `alone` (Households of one) for each Wave with a Household
#'   column, in date order. `fz_household_ids()`: `dataset`, `record_id`,
#'   `household_id` and `source_value` (the Household column's value), Wave by
#'   Wave. `fz_household_events()`: `household_id`, `dataset`, `kind` and
#'   `other`, in order.
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
#' waves <- fz_mapping(p)$datasets$waves
#' waves[[1]]$householdColumn <- "postcode"
#' waves[[2]]$householdColumn <- "post_code"
#' fz_choose_waves(p, waves)
#' fz_wave_households(p)
#' fz_apply_cleaning(p)
#' fz_run_matching(p)
#' head(fz_household_ids(p))
#' head(fz_household_events(p))
#' fz_close_project(p)
fz_wave_households <- function(p) {
  check_project(p)
  datasets <- fz_mapping(p)$datasets
  waves <- if (identical(datasets$mode, "panel")) Filter(function(w) !is.null(w$householdColumn), datasets$waves)
  out <- data.frame(dataset = numeric(), households = numeric(), records = numeric(), alone = numeric())
  for (w in waves) {
    out <- rbind(out, DBI::dbGetQuery(p$con, sprintf("WITH h AS (
        SELECT nullif(trim(CAST(%s AS VARCHAR)), '') AS household, record_id FROM %s
      ), sizes AS (
        SELECT count(*) AS n FROM h GROUP BY household, CASE WHEN household IS NULL THEN record_id END
      )
      SELECT %s::DOUBLE AS dataset, count(*)::DOUBLE AS households, coalesce(sum(n), 0)::DOUBLE AS records,
        (count(*) FILTER (WHERE n = 1))::DOUBLE AS alone FROM sizes",
      sql_identifier(w$householdColumn), raw_table(w$dataset), w$dataset)))
  }
  out
}

#' @rdname fz_wave_households
#' @export
fz_household_ids <- function(p) {
  check_project(p)
  datasets <- run_datasets(p)
  if (!is_panel(datasets)) {
    return(data.frame(dataset = numeric(), record_id = numeric(), household_id = character(), source_value = character()))
  }
  DBI::dbGetQuery(p$con, sprintf("SELECT dataset, record_id, household_id, source_value FROM household_ids
    ORDER BY %s, record_id", wave_position_sql(datasets, "dataset")))
}

#' @rdname fz_wave_households
#' @export
fz_household_events <- function(p) {
  check_project(p)
  DBI::dbGetQuery(p$con, "SELECT household_id, dataset, kind, other FROM household_events ORDER BY seq")
}

# What linking Households needs besides the run: each Wave's Household
# column from the saved Mapping (choosing one needs no Cleaning), and the
# place Fields of the run's Mapping and fuzzy settings.
household_plan <- function(p, run_mapping, fuzzy) {
  datasets <- fz_mapping(p)$datasets
  waves <- if (identical(datasets$mode, "panel")) Filter(function(w) !is.null(w$householdColumn), datasets$waves)
  columns <- stats::setNames(lapply(waves, `[[`, "householdColumn"), vapply(waves, function(w) as.character(w$dataset), ""))
  places <- if (!is.null(fuzzy)) Filter(function(s) s$field_type %in% c("address", "areaCode", "coordinates"),
    scored_fields(fuzzy, run_mapping))
  list(columns = columns, places = places)
}

# Household IDs in the order they were given out.
id_order <- function(ids) order(nchar(ids), ids, method = "radix")

# The distinct IDs of `ids`, most often first, then in the order given out.
by_votes <- function(ids) {
  if (length(ids) == 0) return(character())
  counts <- table(ids)
  names(counts)[order(-as.numeric(counts), nchar(names(counts)), names(counts), method = "radix")]
}

# Links each Wave's Households to earlier ones through the Panel members they
# share, after Panel IDs are given out, and stores their Household IDs and
# events, inside the caller's transaction.
link_households <- function(p, datasets, plan) {
  had_rows <- DBI::dbGetQuery(p$con, "SELECT dataset, record_id, household_id FROM household_ids")
  had <- stats::setNames(had_rows$household_id, paste(had_rows$dataset, had_rows$record_id))
  DBI::dbExecute(p$con, "DELETE FROM household_ids")
  DBI::dbExecute(p$con, "DELETE FROM household_events")
  if (!is_panel(datasets)) return(invisible())
  panel_rows <- DBI::dbGetQuery(p$con, "SELECT dataset, record_id, panel_id FROM panel_ids")
  panel_ids <- stats::setNames(panel_rows$panel_id, paste(panel_rows$dataset, panel_rows$record_id))
  next_id <- query_value(p$con, "SELECT coalesce(max(next), 1) FROM household_id_next")

  # shortcut: Households are linked in R lists; fine to some 10^5 Households a Wave, else port to SQL.
  latest <- character() # Panel member -> Household ID
  seen <- list() # Household ID -> where last seen
  merged_into <- character()
  used <- character()
  events <- list()
  ids <- list()
  last_position <- NULL
  resolve <- function(id) {
    while (!is.na(merged_into[id])) id <- merged_into[[id]]
    id
  }
  for (position in seq_along(datasets$waves)) {
    wave <- datasets$waves[[position]]
    column <- plan$columns[[as.character(wave$dataset)]]
    if (is.null(column)) next
    last_position <- position
    households <- wave_households(p, wave$dataset, column, panel_ids, plan$places)
    # How many members each earlier Household ID gives each Household.
    shared <- data.frame(i = integer(), id = character(), n = numeric())
    for (i in seq_along(households)) {
      known <- households[[i]]$members[households[[i]]$members %in% names(latest)]
      if (length(known) == 0) next
      counts <- table(vapply(latest[known], resolve, ""))
      shared <- rbind(shared, data.frame(i = i, id = names(counts), n = as.numeric(counts)))
    }
    shared$place <- place_agreement(p, plan$places, households, shared, seen, wave$dataset)
    candidates <- shared[order(-shared$n, -shared$place, nchar(shared$id), shared$id, shared$i, method = "radix"), ]
    given <- rep(NA_character_, length(households))
    carried <- character()
    for (k in seq_len(nrow(candidates))) {
      i <- candidates$i[k]
      if (is.na(given[i]) && !candidates$id[k] %in% carried) {
        given[i] <- candidates$id[k]
        carried <- c(carried, candidates$id[k])
      }
    }
    for (i in which(is.na(given))) {
      household <- households[[i]]
      votes <- had[paste(household$dataset, household$records)]
      votes <- by_votes(votes[!is.na(votes)])
      id <- votes[!votes %in% used][1]
      if (is.na(id)) {
        repeat {
          id <- sprintf("H%06d", as.integer(next_id))
          next_id <- next_id + 1
          if (!id %in% used) break
        }
      }
      used <- c(used, id)
      from <- candidates$id[candidates$i == i][1]
      events[[length(events) + 1]] <- list(position, wave$dataset, id, if (is.na(from)) "new" else "split", from)
      given[i] <- id
    }
    used <- union(used, given)
    # Earlier Households not carried on whose members are here merged into
    # the Household holding most of them.
    gone <- data.frame(id = character(), into = character())
    for (i in seq_along(households)) {
      known <- households[[i]]$members[households[[i]]$members %in% names(latest)]
      if (length(known) == 0) next
      was <- vapply(latest[known], resolve, "")
      was <- was[!was %in% carried]
      if (length(was)) gone <- rbind(gone, data.frame(id = unname(was), into = given[i]))
    }
    new_merges <- character()
    for (id in unique(gone$id)[id_order(unique(gone$id))]) {
      into <- by_votes(gone$into[gone$id == id])[1]
      events[[length(events) + 1]] <- list(position, wave$dataset, id, "merged", into)
      new_merges[id] <- into
    }
    merged_into <- c(merged_into, new_merges)
    for (i in seq_along(households)) {
      household <- households[[i]]
      latest[household$members] <- given[i]
      seen[[given[i]]] <- list(position = position, dataset = household$dataset, place_record = household$place_record)
      ids[[length(ids) + 1]] <- data.frame(dataset = household$dataset, record_id = household$records,
        household_id = given[i], source_value = household$value)
    }
  }
  if (!is.null(last_position)) {
    ended <- names(seen)[vapply(seen, function(s) s$position < last_position, TRUE) & !names(seen) %in% names(merged_into)]
    for (id in ended[id_order(ended)]) {
      events[[length(events) + 1]] <- list(seen[[id]]$position, seen[[id]]$dataset, id, "ended", NA_character_)
    }
  }
  if (length(ids)) DBI::dbAppendTable(p$con, "household_ids", do.call(rbind, ids))
  if (length(events)) {
    positions <- vapply(events, `[[`, 0, 1)
    events <- events[order(positions, method = "radix")]
    DBI::dbAppendTable(p$con, "household_events", data.frame(seq = seq_along(events) - 1,
      dataset = vapply(events, `[[`, 0, 2), household_id = vapply(events, `[[`, "", 3),
      kind = vapply(events, `[[`, "", 4), other = vapply(events, function(e) as.character(e[[5]]), "")))
  }
  DBI::dbExecute(p$con, "DELETE FROM household_id_next")
  DBI::dbExecute(p$con, sprintf("INSERT INTO household_id_next VALUES (%s)", format(next_id, scientific = FALSE)))
  invisible()
}

# The Households of Wave `dataset` by its Household `column`, in order of
# their first Record: its Records, distinct Panel members, value, and the
# Record holding its most common place.
wave_households <- function(p, dataset, column, panel_ids, places) {
  rows <- DBI::dbGetQuery(p$con, sprintf("SELECT record_id, nullif(trim(CAST(%s AS VARCHAR)), '') AS value
    FROM %s ORDER BY record_id", sql_identifier(column), raw_table(dataset)))
  key <- ifelse(is.na(rows$value), paste0("\r", rows$record_id), paste0("v", rows$value))
  place_of <- place_values(p, dataset, places)
  lapply(split(seq_len(nrow(rows)), factor(key, levels = unique(key))), function(at) {
    records <- rows$record_id[at]
    members <- unique(panel_ids[paste(dataset, records)])
    place <- place_of[as.character(records)]
    place_record <- records[1]
    if (length(place_of) && any(!is.na(place))) {
      filled <- !is.na(place)
      counts <- table(factor(place[filled], levels = unique(place[filled])))
      # The most common place; on a tie, the one whose first Record comes first.
      place_record <- records[filled][match(names(counts)[which.max(counts)], place[filled])]
    }
    list(dataset = dataset, value = rows$value[at[1]], records = records,
      members = members[!is.na(members)], place_record = place_record)
  })
}

# Each Record's cleaned place values of Dataset `dataset`, as one text, named
# by Record ID.
place_values <- function(p, dataset, places) {
  if (length(places) == 0) return(character())
  table <- clean_table(dataset)
  columns <- DBI::dbGetQuery(p$con, "SELECT column_name FROM information_schema.columns
    WHERE table_name = ? ORDER BY ordinal_position", params = list(table))$column_name
  fields <- vapply(places, function(s) s$scoring$field, "")
  columns <- columns[vapply(columns, function(c) any(c == fields | startsWith(c, paste0(fields, "__"))), TRUE)]
  if (length(columns) == 0) return(character())
  text <- paste(sprintf("coalesce(CAST(%s AS VARCHAR), '')", sql_identifier(columns)), collapse = ", '|', ")
  rows <- DBI::dbGetQuery(p$con, sprintf("SELECT record_id, concat(%s) AS place FROM %s", text, table))
  stats::setNames(rows$place, rows$record_id)
}

# For each row of `shared` (a Household and an earlier Household ID sharing
# members), how far their places agree: the credit of each place Field's
# level, summed.
place_agreement <- function(p, places, households, shared, seen, dataset) {
  out <- numeric(nrow(shared))
  if (length(places) == 0 || nrow(shared) == 0) return(out)
  earlier <- vapply(shared$id, function(id) if (is.null(seen[[id]])) NA_real_ else seen[[id]]$dataset, 0)
  credits <- sprintf("CASE %%s WHEN 'exact' THEN 1 WHEN 'close' THEN %s WHEN 'partial' THEN %s ELSE 0 END",
    rust_num(CLOSE_CREDIT), rust_num(PARTIAL_CREDIT))
  levels <- vapply(places, function(s) sprintf(credits, comparison_sql(s, "x", "y")$level), "")
  for (d in unique(earlier[!is.na(earlier)])) {
    rows <- which(earlier == d)
    values <- paste(sprintf("(%d, %s, %s)", rows,
      vapply(shared$i[rows], function(i) format(households[[i]]$place_record, scientific = FALSE), ""),
      vapply(shared$id[rows], function(id) format(seen[[id]]$place_record, scientific = FALSE), "")), collapse = ", ")
    got <- DBI::dbGetQuery(p$con, sprintf("SELECT v.n, (%s)::DOUBLE AS credit FROM (VALUES %s) v(n, a, b)
      JOIN %s x ON x.record_id = v.a JOIN %s y ON y.record_id = v.b",
      paste(levels, collapse = " + "), values, sounds_sql(places, clean_table(dataset)), sounds_sql(places, clean_table(d))))
    out[got$n] <- got$credit
  }
  out
}
