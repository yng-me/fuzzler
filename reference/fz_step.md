# Cleaning steps

Each step turns a Field's values into more comparable ones; a Field's
steps run in order, and leave the imported data unchanged. Every step
can be switched off with `enabled = FALSE` without losing its settings.

## Usage

``` r
fz_step_placeholders(values = PLACEHOLDERS, enabled = TRUE)

fz_step_trim(enabled = TRUE)

fz_step_collapse_spaces(enabled = TRUE)

fz_step_lowercase(enabled = TRUE)

fz_step_uppercase(enabled = TRUE)

fz_step_letters_and_digits(enabled = TRUE)

fz_step_phone_digits(country_code = "44", trunk_prefix = "0", enabled = TRUE)

fz_step_remove_accents(enabled = TRUE)

fz_step_comma_name_order(enabled = TRUE)

fz_step_read_date(day_first = TRUE, enabled = TRUE)

fz_step_replace_words(replacements, enabled = TRUE)

fz_step_remove_words(words, enabled = TRUE)

fz_step_remove_trailing_words(words, enabled = TRUE)

fz_step_punctuation(enabled = TRUE)

fz_step_replace(find, with, regex = FALSE, enabled = TRUE)

fz_step_read_coordinates(projected = FALSE, reversed = FALSE, enabled = TRUE)

fz_step_read_area_code(widths = integer(), enabled = TRUE)

fz_step_map_values(map, enabled = TRUE)
```

## Arguments

- values, words:

  Character vectors of words or values.

- enabled:

  Whether the step runs.

- country_code, trunk_prefix:

  The international dialling code and the national trunk prefix.

- day_first:

  Whether `05/03/2023` is the 5th of March.

- find, with, regex:

  What to replace, with what, and whether `find` is a regular
  expression.

- projected, reversed:

  How a point is written.

- widths:

  The characters in each level of an area code.

- map, replacements:

  A named character vector, `c(from = "to")`.

## Value

A `fuzzle_step`.

## Details

- `fz_step_placeholders()`: blanks values that mean "unknown", compared
  after trimming and ignoring case.

- `fz_step_trim()`, `fz_step_collapse_spaces()`: remove outer
  whitespace; turn every run of whitespace into one space.

- `fz_step_lowercase()`, `fz_step_uppercase()`.

- `fz_step_letters_and_digits()`: removes everything else, spaces
  included.

- `fz_step_phone_digits()`: keeps a phone number's digits, turning the
  international form for `country_code` into the national one.

- `fz_step_remove_accents()`: `é` becomes `e`.

- `fz_step_comma_name_order()`: `Family, Given Middle` as
  `Given Middle Family`.

- `fz_step_read_date()`: reads common date formats as `YYYY-MM-DD`; a
  value that can't be read becomes blank. `day_first` settles
  `05/03/2023`.

- `fz_step_replace_words()`, `fz_step_map_values()`: swap whole words,
  or whole values, for others.

- `fz_step_remove_words()`: removes these whole words wherever they are.

- `fz_step_remove_trailing_words()`: removes them from the end, again
  and again, but never the first word.

- `fz_step_punctuation()`: removes apostrophes and turns other
  punctuation and symbols into spaces.

- `fz_step_replace()`: replaces every occurrence of `find`, a regular
  expression when `regex = TRUE`.

- `fz_step_read_coordinates()`: reads a point as two numbers, written
  `north east`: latitude and longitude, or with `projected` Y and X in
  metres. The source gives latitude (or X) first unless `reversed`.

- `fz_step_read_area_code()`: reads an administrative code as its
  levels: from one code cut into levels of `widths` characters, or with
  no widths from a column per level.

## Examples

``` r
fz_field("sex", "categorical", a = "sex", cleaning = list(
  fz_step_trim(),
  fz_step_lowercase(),
  fz_step_map_values(c(m = "male", f = "female"))
))
#> <fuzzle field> sex (categorical)
#>   A: sex 
#>   B: - 
#>   cleaning: trim, lowercase, mapValues 
```
