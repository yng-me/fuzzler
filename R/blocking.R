# Blocking (as the engine's blocking.rs): the keys that decide which Records
# are compared at all.

KEY_SEPARATOR <- " \u00b7 "
EARTH_RADIUS <- 6371008.8
METRES_PER_DEGREE <- EARTH_RADIUS * pi / 180

# The engine registers `soundex` from the rphonetic crate (US English, with
# the H/W rule) on ASCII letters only. This macro is the same algorithm in
# SQL: map the letters to digits, H and W after the first letter dropped;
# keep a digit only when it differs from the one before; drop vowels' zeros.
SOUNDEX_MACRO <- "CREATE OR REPLACE TEMP MACRO soundex(s) AS (
  list_transform([upper(regexp_replace(s, '[^A-Za-z]', '', 'g'))], lambda letters:
    CASE WHEN letters = '' THEN NULL ELSE
      left(letters, 1) || rpad(left(array_to_string(list_filter(list_transform(
        list_filter(string_split(translate(left(letters, 1) || replace(replace(substr(letters, 2), 'H', ''), 'W', ''),
          'ABCDEFGHIJKLMNOPQRSTUVWXYZ', '01230120022455012623010202'), ''),
          lambda d, i: i = 1 OR d <> string_split(translate(left(letters, 1) || replace(replace(substr(letters, 2), 'H', ''), 'W', ''),
            'ABCDEFGHIJKLMNOPQRSTUVWXYZ', '01230120022455012623010202'), '')[i - 1])[2:],
        lambda d: d), lambda d: d <> '0'), ''), 3), 3, '0')
    END)[1])"

# Registers `double_metaphone` for a run's Blocking rules: the codes of every
# value a Double Metaphone key reads, looked up from a temp table.
# shortcut: codes are computed in R (R/metaphone.R), one value at a time; port to SQL if runs with many distinct values get slow.
prepare_double_metaphone <- function(p, blocking, tables) {
  keys <- Filter(function(k) k$transform$kind == "doubleMetaphone", unlist(lapply(blocking, `[[`, "keys"), recursive = FALSE))
  if (length(keys) == 0) return(invisible())
  values <- unique(unlist(lapply(tables, function(table) lapply(keys, function(k) {
    DBI::dbGetQuery(p$con, sprintf("SELECT DISTINCT %s AS v FROM %s c WHERE v IS NOT NULL", key_column_sql(k, "c"), table))$v
  }))))
  codes <- data.frame(value = as.character(values), code = double_metaphone(as.character(values)))
  DBI::dbWriteTable(p$con, "metaphone_codes", codes, temporary = TRUE, overwrite = TRUE)
  DBI::dbExecute(p$con, "CREATE OR REPLACE TEMP MACRO double_metaphone(s) AS (SELECT code FROM temp.main.metaphone_codes WHERE value = s)")
  invisible()
}

# SQL for the cleaned value one key part reads, before its transform.
key_column_sql <- function(key, alias) {
  column <- if (is.null(key$part)) key$field else paste0(key$field, "__", key$part)
  sprintf("CAST(%s.%s AS VARCHAR)", alias, sql_identifier(column))
}

key_sql <- function(key, alias, projected) {
  transform_sql(key$transform, key_column_sql(key, alias), key$field %in% projected)
}

transform_sql <- function(transform, value, projected) {
  switch(transform$kind,
    whole = value,
    firstChars = sprintf("left(%s, %d)", value, transform$count),
    soundex = sprintf("soundex(%s)", value),
    doubleMetaphone = sprintf("double_metaphone(%s)", value),
    # A cleaned date is YYYY-MM-DD; a year part is already the year.
    year = sprintf("left(%s, 4)", value),
    gridCell = grid_cell_sql(value, transform$metres, projected),
    # A read area code is levels with a space between each; trailing levels
    # of zeros are not known.
    firstLevels = sprintf("CASE WHEN len(string_split(regexp_replace(%s, '( 0+)+$', ''), ' ')) >= %d THEN array_to_string(string_split(%s, ' ')[1:%d], ' ') END",
      value, transform$count, value, transform$count)
  )
}

all_filled <- function(parts) paste(sprintf("nullif(%s, '') IS NOT NULL", parts), collapse = " AND ")

# A Record's key under `rule`: its parts joined with ` . `, or NULL when any is blank.
rule_key_sql <- function(rule, alias, projected) {
  parts <- vapply(rule$keys, key_sql, "", alias = alias, projected = projected)
  if (length(parts) == 0) return("NULL::VARCHAR")
  sprintf("CASE WHEN %s THEN concat_ws('%s', %s) END", all_filled(parts), KEY_SEPARATOR, paste(parts, collapse = ", "))
}

north_east <- function(value) {
  sprintf("TRY_CAST(split_part(%s, ' ', %d) AS DOUBLE)", value, 1:2)
}

row_degrees <- function(metres) metres / METRES_PER_DEGREE

cell_degrees <- function(row, metres) {
  rows <- rust_num(row_degrees(metres))
  sprintf("(%d / (%s * cos(radians(least(89.0, greatest(abs(%s * %s), abs((%s + 1) * %s)))))))",
    metres, rust_num(METRES_PER_DEGREE), row, rows, row, rows)
}

grid_cell_sql <- function(value, metres, projected) {
  ne <- north_east(value)
  if (projected) {
    return(sprintf("floor(%s / %d)::BIGINT || ':' || floor(%s / %d)::BIGINT", ne[1], metres, ne[2], metres))
  }
  row <- sprintf("floor(%s / %s)::BIGINT", ne[1], rust_num(row_degrees(metres)))
  sprintf("%s || ':' || floor(%s / %s)::BIGINT", row, ne[2], cell_degrees(row, metres))
}

nearby_cells_sql <- function(value, metres, projected) {
  ne <- north_east(value)
  if (projected) {
    row <- sprintf("floor(%s / %d)::BIGINT", ne[1], metres)
    column <- sprintf("floor(%s / %d)::BIGINT", ne[2], metres)
    return(sprintf("flatten(list_transform(range(-1, 2), lambda grid_dy: list_transform(range(-1, 2), lambda grid_dx: (%s + grid_dy) || ':' || (%s + grid_dx))))", row, column))
  }
  rows <- rust_num(row_degrees(metres))
  row <- sprintf("floor(%s / %s)::BIGINT", ne[1], rows)
  # The point's surroundings, widest at their edge nearer a pole.
  across <- sprintf("(%d / (%s * cos(radians(least(89.0, abs(%s) + %s)))))", metres, rust_num(METRES_PER_DEGREE), ne[1], rows)
  width <- cell_degrees("grid_row", metres)
  sprintf("flatten(list_transform(range(%s - 1, %s + 2), lambda grid_row: list_transform(range(floor((%s - %s) / %s)::BIGINT, floor((%s + %s) / %s)::BIGINT + 1),lambda grid_column: grid_row || ':' || grid_column)))",
    row, row, ne[2], across, width, ne[2], across, width)
}

# With a Grid cell key: the list of keys a Record shares a Block with.
nearby_keys_sql <- function(rule, alias, projected) {
  kinds <- vapply(rule$keys, function(k) k$transform$kind, "")
  if (!"gridCell" %in% kinds) return(NULL)
  lists <- vapply(rule$keys, function(k) {
    if (k$transform$kind == "gridCell") nearby_cells_sql(key_column_sql(k, alias), k$transform$metres, k$field %in% projected)
    else sprintf("[%s]", key_sql(k, alias, projected))
  }, "")
  joined <- lists[1]
  for (i in seq_along(lists)[-1]) {
    n <- i - 2L
    joined <- sprintf("flatten(list_transform(%s, lambda key_a%d: list_transform(%s, lambda key_b%d: key_a%d || '%s' || key_b%d)))",
      joined, n, lists[i], n, n, KEY_SEPARATOR, n)
  }
  parts <- vapply(rule$keys, key_sql, "", alias = alias, projected = projected)
  sprintf("CASE WHEN %s THEN %s END", all_filled(parts), joined)
}

# SQL finding a rule's Candidate pairs: statements preparing its keys, then a
# SELECT of the pairs (a, b).
candidate_sql <- function(rule, left, right, limit, projected) {
  key <- rule_key_sql(rule, "c", projected)
  if (!is.null(right)) {
    y_table <- "block_y"
    make_y <- sprintf("CREATE OR REPLACE TEMP TABLE block_y AS SELECT record_id, %s AS k FROM %s c", key, right)
    all_keys <- "SELECT k FROM block_x UNION ALL SELECT k FROM block_y"
    once <- ""
  } else {
    y_table <- "block_x"
    make_y <- NULL
    all_keys <- "SELECT k FROM block_x"
    once <- "AND x.record_id < y.record_id"
  }
  prepare <- c(
    sprintf("CREATE OR REPLACE TEMP TABLE block_x AS SELECT record_id, %s AS k FROM %s c", key, left),
    make_y,
    sprintf("CREATE OR REPLACE TEMP TABLE block_common AS SELECT k FROM (%s) WHERE k IS NOT NULL GROUP BY k HAVING count(*) > %s",
      all_keys, format(limit, scientific = FALSE))
  )
  x_table <- "block_x"
  nearby <- nearby_keys_sql(rule, "c", projected)
  if (!is.null(nearby)) {
    prepare <- c(prepare, sprintf("CREATE OR REPLACE TEMP TABLE block_near AS SELECT record_id, unnest(%s) AS k FROM %s c", nearby, left))
    x_table <- "block_near"
  }
  select <- sprintf("SELECT x.record_id AS a, y.record_id AS b
         FROM %s x JOIN %s y ON x.k = y.k %s
         WHERE x.k IS NOT NULL AND x.k NOT IN (SELECT k FROM block_common)", x_table, y_table, once)
  list(prepare = prepare, pairs = select)
}

# Names of the Fields whose points are projected metres.
projected_fields <- function(mapping) {
  names <- vapply(mapping$fields, function(f) {
    any(vapply(f$cleaning, function(s) isTRUE(s$enabled) && s$step == "readCoordinates" && isTRUE(s$projected), TRUE))
  }, TRUE)
  vapply(mapping$fields, `[[`, "", "name")[names]
}
