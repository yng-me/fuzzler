options(fuzzler.quiet = TRUE)

fixture <- function(name) normalizePath(test_path("fixtures", name))

# A fresh project in its own temporary folder, closed when the calling test ends.
new_project <- function(name = "test", env = parent.frame()) {
  dir <- tempfile("fuzzle-test-")
  dir.create(dir)
  p <- fz_create_project(file.path(dir, name))
  do.call(on.exit, list(substitute(close_quietly(p), list(p = p)), add = TRUE), envir = env)
  p
}

close_quietly <- function(p) if (isTRUE(p$open)) fz_close_project(p)

# A temporary text file holding `lines`.
text_file <- function(lines, ext = ".csv") {
  path <- tempfile(fileext = ext)
  writeLines(lines, path)
  path
}

expect_fuzzle_error <- function(code, expected) {
  error <- tryCatch(code, fuzzler_error = function(e) e)
  expect_s3_class(error, "fuzzler_error")
  expect_equal(error$code, expected)
}
