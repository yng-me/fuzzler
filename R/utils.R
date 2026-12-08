`%||%` <- function(x, y) if (is.null(x)) y else x

# JSON as the engine's serde writes it: scalars unboxed, no pretty-printing.
to_json <- function(x) {
  f64_decimals(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA)))
}

# serde writes a whole f64 as `10.0` where jsonlite writes `10`. The engine's
# f64 fields in stored JSON are a comparison's weight and cutoffs and a hard
# rule's amount (fuzzy.rs); every other number is an integer to it.
f64_decimals <- function(json) {
  json <- gsub('([{,]"(weight|amount)":-?[0-9]+)([,}])', "\\1.0\\3", json)
  cutoffs <- gregexpr('"cutoffs":\\{[^{}]*\\}', json)
  regmatches(json, cutoffs) <- lapply(regmatches(json, cutoffs), function(m) {
    gsub("(:-?[0-9]+)([,}])", "\\1.0\\2", m)
  })
  json
}

# JSON read so that writing it back gives the same shape: arrays stay lists.
from_json <- function(json) jsonlite::fromJSON(json, simplifyVector = FALSE)

# Stage messages; silenced with options(fuzzler.quiet = TRUE) or suppressMessages().
fz_message <- function(text) {
  if (!isTRUE(getOption("fuzzler.quiet"))) message(text)
}
