# Comparing two Records Field by Field and scoring them (as the engine's
# compare.rs and pairs.rs). Every Comparator is one SQL expression over two
# cleaned Records.

PHONE_DIGITS <- 7L
CLOSE_CREDIT <- 0.8
PARTIAL_CREDIT <- 0.5

# The switched-on comparisons whose Field is in `mapping`, with its type.
scored_fields <- function(settings, mapping) {
  out <- list()
  for (scoring in settings$comparisons) {
    if (!isTRUE(scoring$enabled)) next
    field <- Filter(function(f) f$name == scoring$field, mapping$fields)
    if (length(field) == 0) next
    out[[length(out) + 1]] <- list(scoring = scoring, field_type = field[[1]]$fieldType,
      projected = scoring$field %in% projected_fields(mapping), years_between = 0)
  }
  out
}

sound_column <- function(field, part = NULL) {
  if (is.null(part)) paste0(field, "__soundex") else paste0(field, "__", part, "__soundex")
}

token_jaccard <- function(a, b) {
  ta <- sprintf("list_distinct(string_split(%s, ' '))", a)
  tb <- sprintf("list_distinct(string_split(%s, ' '))", b)
  sprintf("len(list_intersect(%s, %s)) / len(list_distinct(list_concat(%s, %s)))", ta, tb, ta, tb)
}

area_code_counts_sql <- function(x, y) {
  known <- function(v) sprintf("len(string_split(regexp_replace(%s, '( 0+)+$', ''), ' '))", v)
  sprintf("list_transform([[string_split(%s, ' '), string_split(%s, ' ')]], lambda ab: list_transform([least(%s, %s)], lambda k: [greatest(len(ab[1]), len(ab[2])), k, coalesce(nullif(list_position(list_transform(range(1, k + 1), lambda i: ab[1][i] = ab[2][i]), false), 0), k + 1) - 1])[1])[1]",
    x, y, known(x), known(y))
}

# SQL for a Field's level (as text) and similarity (or NULL), comparing
# clean-table aliases `x` and `y`.
comparison_sql <- function(scored, x, y) {
  scoring <- scored$scoring
  field <- scoring$field
  column <- sql_identifier(field)
  part <- function(alias, name) sprintf("%s.%s", alias, sql_identifier(paste0(field, "__", name)))
  vx <- sprintf("%s.%s", x, column)
  vy <- sprintf("%s.%s", y, column)
  close <- rust_num(scoring$cutoffs$close)
  partial <- rust_num(scoring$cutoffs$partial)
  before <- ""
  similarity <- "NULL::DOUBLE"
  levels <- ""
  kind <- comparator_kind(scoring$comparator)
  if (kind == "jaroWinkler") {
    similarity <- sprintf("jaro_winkler_similarity(%s, %s)", vx, vy)
    levels <- sprintf("WHEN %s >= %s THEN 'close' WHEN %s >= %s THEN 'partial'", similarity, close, similarity, partial)
  } else if (kind == "id") {
    levels <- sprintf("WHEN damerau_levenshtein(%s, %s) = 1 THEN 'close'", vx, vy)
  } else if (kind == "email") {
    levels <- sprintf("WHEN split_part(%s, '@', 1) = split_part(%s, '@', 1) THEN 'partial'", vx, vy)
  } else if (kind == "phone") {
    levels <- sprintf("WHEN length(%s) >= %d AND right(%s, %d) = right(%s, %d)\n                 THEN 'close'",
      vx, PHONE_DIGITS, vx, PHONE_DIGITS, vy, PHONE_DIGITS)
  } else if (kind == "postcode") {
    # A cleaned UK postcode's last three characters are the inward code.
    levels <- sprintf("WHEN length(%s) > 3 AND left(%s, length(%s) - 3) = left(%s, length(%s) - 3)\n                 THEN 'partial'",
      vx, vx, vx, vy, vy)
  } else if (kind == "date") {
    p <- function(v, from, len) sprintf("substr(%s, %d, %d)", v, from, len)
    yx <- p(vx, 1, 4); mx <- p(vx, 6, 2); dx <- p(vx, 9, 2)
    yy <- p(vy, 1, 4); my <- p(vy, 6, 2); dy <- p(vy, 9, 2)
    same <- sprintf("((%s = %s)::INT + (%s = %s)::INT + (%s = %s)::INT)", yx, yy, mx, my, dx, dy)
    levels <- sprintf("WHEN %s = 2 OR (%s = %s AND %s = %s AND %s = %s) THEN 'close'\n                     WHEN abs(TRY_CAST(%s AS INT) - TRY_CAST(%s AS INT)) <= 1 THEN 'partial'",
      same, yx, yy, mx, dy, dx, my, yx, yy)
  } else if (kind == "personName") {
    jw <- function(a, b) sprintf("coalesce(jaro_winkler_similarity(%s, %s), 0)", a, b)
    sound <- function(alias, part) sprintf("%s.%s", alias, sql_identifier(sound_column(field, part)))
    sounds <- function(part = NULL) sprintf("%s = %s", sound(x, part), sound(y, part))
    if (scored$field_type == "personName") {
      gx <- part(x, "given"); fx <- part(x, "family"); gy <- part(y, "given"); fy <- part(y, "family")
      similarity <- sprintf("greatest((%s + %s) / 2, (%s + %s) / 2)", jw(gx, gy), jw(fx, fy), jw(gx, fy), jw(fx, gy))
      agree <- sprintf("(%s AND %s)", sounds("given"), sounds("family"))
    } else {
      similarity <- jw(vx, vy)
      agree <- sounds()
    }
    levels <- sprintf("WHEN %s >= %s THEN 'close' WHEN %s >= %s OR coalesce(%s, FALSE) THEN 'partial'",
      similarity, close, similarity, partial, agree)
  } else if (kind == "address") {
    similarity <- token_jaccard(vx, vy)
    px <- part(x, "postcode"); py <- part(y, "postcode"); hx <- part(x, "house_number"); hy <- part(y, "house_number")
    levels <- sprintf("WHEN %s >= %s OR (%s = %s AND %s = %s) THEN 'close'\n                 WHEN %s >= %s THEN 'partial'",
      similarity, close, px, py, hx, hy, similarity, partial)
  } else if (kind == "organisation") {
    similarity <- sprintf("greatest(jaro_winkler_similarity(%s, %s), %s)", vx, vy, token_jaccard(vx, vy))
    levels <- sprintf("WHEN %s >= %s THEN 'close' WHEN %s >= %s THEN 'partial'", similarity, close, similarity, partial)
  } else if (kind == "distance") {
    d <- scoring$comparator$distance
    number <- function(alias, name) sprintf("TRY_CAST(%s AS DOUBLE)", part(alias, name))
    nx <- number(x, "north"); ex <- number(x, "east"); ny <- number(y, "north"); ey <- number(y, "east")
    similarity <- if (scored$projected) {
      sprintf("sqrt(pow(%s - %s, 2) + pow(%s - %s, 2))", nx, ny, ex, ey)
    } else {
      sprintf("2 * %s * asin(sqrt(pow(sin(radians(%s - %s) / 2), 2) + cos(radians(%s)) * cos(radians(%s)) * pow(sin(radians(%s - %s) / 2), 2)))",
        rust_num(EARTH_RADIUS), ny, nx, nx, ny, ey, ex)
    }
    levels <- sprintf("WHEN %s <= %d THEN 'exact' WHEN %s <= %d THEN 'close' WHEN %s <= %d THEN 'partial'",
      similarity, d$exact, similarity, d$close, similarity, d$partial)
  } else if (kind == "age") {
    # An age that isn't a number is missing; the second side's age less the
    # years between is compared with the first's.
    ax <- sprintf("TRY_CAST(%s AS DOUBLE)", vx)
    ay <- sprintf("TRY_CAST(%s AS DOUBLE)", vy)
    apart <- sprintf("abs(%s - %s - %s)", ay, ax, rust_num(scored$years_between))
    before <- sprintf("WHEN %s IS NULL OR %s IS NULL THEN 'missing' WHEN %s < 1 THEN 'exact' ", ax, ay, apart)
    levels <- sprintf("WHEN %s < 2 THEN 'close' WHEN %s < 3 THEN 'partial'", apart, apart)
  } else if (kind == "areaCode") {
    n <- area_code_counts_sql(vx, vy)
    before <- sprintf("WHEN %s[2] < %s[1] AND %s[3] = %s[2] AND %s[3] >= greatest(%s[1] - 2, 1) THEN 'partial' WHEN %s[2] < %s[1] THEN 'disagree' ",
      n, n, n, n, n, n, n, n)
    levels <- sprintf("WHEN %s[3] = %s[1] - 1 AND %s[3] >= 1 THEN 'close' WHEN %s[3] = %s[1] - 2 AND %s[3] >= 1 THEN 'partial'",
      n, n, n, n, n, n)
  }
  level <- sprintf("CASE WHEN %s IS NULL OR %s IS NULL THEN 'missing'\n              %sWHEN %s = %s THEN 'exact' %s ELSE 'disagree' END",
    vx, vy, before, vx, vy, levels)
  list(level = level, similarity = sprintf("CASE WHEN %s IS NULL OR %s IS NULL THEN NULL ELSE %s END", vx, vy, similarity))
}

# The Records of cleaned table `table` with the Soundex codes the Person name
# Comparators compare, worked out once per Record.
sounds_sql <- function(scored, table) {
  codes <- unlist(lapply(scored, function(f) {
    if (comparator_kind(f$scoring$comparator) != "personName") return(NULL)
    field <- f$scoring$field
    if (f$field_type == "personName") {
      sprintf("soundex(%s) AS %s", sql_identifier(paste0(field, "__", c("given", "family"))),
        sql_identifier(sound_column(field, c("given", "family")[1:2])))
    } else {
      sprintf("soundex(%s) AS %s", sql_identifier(field), sql_identifier(sound_column(field)))
    }
  }))
  if (length(codes) == 0) table else sprintf("(SELECT *, %s FROM %s)", paste(codes, collapse = ", "), table)
}

# SQL for the Score of `scored` Fields under weighted scoring; NULL when every
# Field is missing.
score_sql <- function(scored, scorer, x, y) {
  if (length(scored) == 0) return("NULL::DOUBLE")
  if (identical(scorer$kind, "probabilistic")) return(probabilistic_score_sql(scored, scorer, x, y))
  earned <- character()
  possible <- character()
  for (field in scored) {
    level <- comparison_sql(field, x, y)$level
    weight <- rust_num(field$scoring$weight)
    earned <- c(earned, sprintf("%s * CASE %s WHEN 'exact' THEN 1.0 WHEN 'close' THEN %s\n                                             WHEN 'partial' THEN %s ELSE 0.0 END",
      weight, level, rust_num(CLOSE_CREDIT), rust_num(PARTIAL_CREDIT)))
    possible <- c(possible, sprintf("CASE %s WHEN 'missing' THEN 0.0 ELSE %s END", level, weight))
  }
  sprintf("100.0 * (%s) / nullif(%s, 0)", paste(earned, collapse = " + "), paste(possible, collapse = " + "))
}

# SQL true when any switched-on Hard rule holds between aliases `x` and `y`.
vetoed_sql <- function(settings, x, y) {
  vetoes <- vapply(Filter(function(h) isTRUE(h$enabled), settings$hardRules), function(rule) {
    column <- sql_identifier(if (is.null(rule$part)) rule$field else paste0(rule$field, "__", rule$part))
    vx <- sprintf("%s.%s", x, column)
    vy <- sprintf("%s.%s", y, column)
    if (rule$condition$kind == "differs") {
      sprintf("(%s IS NOT NULL AND %s IS NOT NULL AND %s <> %s)", vx, vy, vx, vy)
    } else {
      sprintf("(abs(TRY_CAST(%s AS DOUBLE) - TRY_CAST(%s AS DOUBLE)) > %s)", vx, vy, rust_num(rule$condition$amount))
    }
  }, "")
  if (length(vetoes) == 0) "FALSE" else paste(vetoes, collapse = " OR ")
}

# SQL selecting, for each pair in table `pairs` with its Exact rules in table
# `exact`, its rules, Score, levels and veto.
scored_pairs_sql <- function(settings, scored, scorer, table_a, table_b) {
  levels <- vapply(scored, function(f) comparison_sql(f, "x", "y")$level, "")
  sprintf("SELECT p.a, p.b, coalesce(e.rules, []::VARCHAR[]) AS rules, %s AS score,
                [%s]::VARCHAR[] AS levels, coalesce(%s, FALSE) AS vetoed
         FROM pairs p LEFT JOIN exact e USING (a, b)
         JOIN %s x ON x.record_id = p.a
         JOIN %s y ON y.record_id = p.b",
    score_sql(scored, scorer, "x", "y"), paste(levels, collapse = ", "), vetoed_sql(settings, "x", "y"),
    sounds_sql(scored, table_a), sounds_sql(scored, table_b))
}

band_sql <- function(upper, lower) {
  sprintf("CASE WHEN vetoed THEN 'nonMatch' WHEN len(rules) > 0 THEN 'match'
              WHEN score >= %d THEN 'match' WHEN score >= %d THEN 'review'
              ELSE 'nonMatch' END", as.integer(upper), as.integer(lower))
}

# Placeholder for slice 6's probabilistic scoring.
probabilistic_score_sql <- function(...) stop("unreachable")
