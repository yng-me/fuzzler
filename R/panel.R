# Panel IDs: the identifier of each Panel member, given out once and kept
# when Waves are added, as they leave the app in exports (as the engine's
# panel_ids.rs).

#' Panel IDs
#'
#' `fz_panel_ids()` gives every Record its Panel ID from the last Panel run.
#' `fz_panel_id_changes()` lists every change of a Record's Panel ID, oldest
#' first; changes are never removed. A member keeps the ID its Records held,
#' earliest Record first, else one brought in from a Wave's Panel ID column;
#' where two members claim one ID the earlier keeps it, and a member left
#' with none takes the next number not yet given out.
#'
#' @inheritParams fz_close_project
#' @return `fz_panel_ids()`: a data frame of `dataset`, `record_id` and
#'   `panel_id`, Wave by Wave in date order; no rows when the last run was not
#'   a Panel. `fz_panel_id_changes()`: a data frame of `changed_at`,
#'   `dataset`, `record_id`, `old` (for a clash, the ID brought in), `new`
#'   and `reason` (`"split"`, `"joined"` or `"broughtInClash"`).
#' @export
#' @example man-roxygen/ex-import.R
#' @example man-roxygen/ex-mapping.R
#' @example man-roxygen/ex-fuzzy.R
#' @examples
#' fz_convert_to_panel(p, "2024-01-01", "2025-01-01")
#' fz_apply_cleaning(p)
#' fz_run_matching(p)
#' head(fz_panel_ids(p))
#' fz_panel_id_changes(p)
#' fz_close_project(p)
fz_panel_ids <- function(p) {
  check_project(p)
  inputs <- query_value(p$con, "SELECT inputs FROM matching_run")
  datasets <- if (!is.na(inputs)) from_json(inputs)$cleaning$datasets
  if (!identical(datasets$mode, "panel")) {
    return(data.frame(dataset = numeric(), record_id = numeric(), panel_id = character()))
  }
  DBI::dbGetQuery(p$con, sprintf("SELECT dataset, record_id, panel_id FROM panel_ids ORDER BY %s, record_id",
    wave_position_sql(datasets, "dataset")))
}

#' @rdname fz_panel_ids
#' @export
fz_panel_id_changes <- function(p) {
  check_project(p)
  DBI::dbGetQuery(p$con, "SELECT changed_at, dataset, record_id, old, new, reason FROM panel_id_changes ORDER BY seq")
}

# Gives every member in `group_stage` of Panel `datasets` its Panel ID,
# inside the caller's transaction, and records every Record whose ID changed.
assign_panel_ids <- function(p, datasets) {
  if (!identical(datasets$mode, "panel")) return(invisible())
  ids <- dataset_ids(datasets)
  # Members' Records by Wave position, then Record ID.
  members <- DBI::dbGetQuery(p$con, "SELECT side, record_id, group_id FROM group_stage ORDER BY side, record_id")
  members$dataset <- ids[members$side + 1]
  key <- paste(members$dataset, members$record_id)
  had <- DBI::dbGetQuery(p$con, "SELECT dataset, record_id, panel_id FROM panel_ids")
  members$had <- had$panel_id[match(key, paste(had$dataset, had$record_id))]
  brought <- do.call(rbind, c(list(had[0, ]), lapply(Filter(function(w) !is.null(w$panelIdColumn), datasets$waves), function(w) {
    value <- sprintf("trim(CAST(%s AS VARCHAR))", sql_identifier(w$panelIdColumn))
    DBI::dbGetQuery(p$con, sprintf("SELECT %s AS dataset, record_id, %s AS panel_id FROM %s WHERE nullif(%s, '') IS NOT NULL",
      w$dataset, value, raw_table(w$dataset), value))
  })))
  members$brought <- brought$panel_id[match(key, paste(brought$dataset, brought$record_id))]

  # Claims are granted in order: each member's Records, the ID it had, then one brought in.
  group <- as.character(rep(members$group_id, each = 2))
  claim <- as.vector(rbind(members$had, members$brought))
  given <- new.env(hash = TRUE)
  taken <- new.env(hash = TRUE)
  # shortcut: claims are granted in an R loop; fine to some 10^6 Records, else port to SQL.
  for (i in which(!is.na(claim))) {
    if (is.null(given[[group[i]]]) && is.null(taken[[claim[i]]])) {
      given[[group[i]]] <- claim[i]
      taken[[claim[i]]] <- TRUE
    }
  }
  next_id <- query_value(p$con, "SELECT coalesce(max(next), 1) FROM panel_id_next")
  groups <- as.character(unique(members$group_id))
  needing <- groups[!vapply(groups, exists, TRUE, envir = given, inherits = FALSE)]
  if (length(needing) > 0) {
    used <- ls(taken, all.names = TRUE)
    numbers <- format(seq(next_id, length.out = length(needing) + length(used)), scientific = FALSE, trim = TRUE)
    numbers <- numbers[!numbers %in% used][seq_along(needing)]
    for (i in seq_along(needing)) given[[needing[i]]] <- numbers[i]
    taken_now <- c(used, numbers)
    next_id <- as.numeric(numbers[length(numbers)]) + 1
  } else {
    taken_now <- ls(taken, all.names = TRUE)
  }
  new <- unlist(mget(as.character(members$group_id), envir = given), use.names = FALSE)

  # Its old ID lives on in another member (split), or in none (joined).
  changed_had <- !is.na(members$had) & members$had != new
  clash <- is.na(members$had) & !is.na(members$brought) & members$brought != new
  changes <- data.frame(
    changed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    dataset = members$dataset, record_id = members$record_id,
    old = ifelse(changed_had, members$had, members$brought), new = new,
    reason = ifelse(changed_had, ifelse(members$had %in% taken_now, "split", "joined"), "broughtInClash")
  )[changed_had | clash, , drop = FALSE]
  changes_from <- query_value(p$con, "SELECT coalesce(max(seq), 0) + 1 FROM panel_id_changes")
  DBI::dbExecute(p$con, "DELETE FROM panel_ids")
  DBI::dbAppendTable(p$con, "panel_ids", data.frame(dataset = members$dataset, record_id = members$record_id, panel_id = new))
  if (nrow(changes) > 0) {
    DBI::dbAppendTable(p$con, "panel_id_changes", cbind(seq = changes_from + seq_len(nrow(changes)) - 1, changes))
  }
  DBI::dbExecute(p$con, "DELETE FROM panel_id_next")
  DBI::dbExecute(p$con, "INSERT INTO panel_id_next VALUES (?, ?)", params = list(next_id, changes_from))
}
