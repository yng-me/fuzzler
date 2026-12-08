`%||%` <- function(x, y) if (is.null(x)) y else x

# JSON as the engine's serde writes it: scalars unboxed, no pretty-printing.
to_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))
}

# JSON read so that writing it back gives the same shape: arrays stay lists.
from_json <- function(json) jsonlite::fromJSON(json, simplifyVector = FALSE)

# Stage messages; silenced with options(fuzzler.quiet = TRUE) or suppressMessages().
fz_message <- function(text) {
  if (!isTRUE(getOption("fuzzler.quiet"))) message(text)
}
