# Double Metaphone (as the rphonetic crate's DoubleMetaphone, which the
# engine registers as `double_metaphone`): the primary code, at most four
# letters. rphonetic ports Apache Commons Codec, and so does this, rule for rule,
# keeping rphonetic's two departures near the start of a word: "CHT"/"CHS"
# read as X before index 2, and a final "IER" before index 4 keeps its R.

METAPHONE_VOWELS <- c("A", "E", "I", "O", "U", "Y")

# The primary codes of `x`, NA where a value is NA or blank.
double_metaphone <- function(x) {
  vapply(x, function(s) if (is.na(s)) NA_character_ else double_metaphone_one(s), "", USE.NAMES = FALSE)
}

double_metaphone_one <- function(value) {
  value <- toupper(trimws(value))
  if (value == "") return(NA_character_)
  chars <- strsplit(value, "")[[1]]
  n <- length(chars)
  max_len <- 4L
  primary <- ""
  alternate <- ""

  # Indexes are 0-based, as in the Java.
  at <- function(i) if (i < 0 || i >= n) "" else chars[i + 1]
  has <- function(start, len, ...) {
    start >= 0 && start + len <= n && paste(chars[(start + 1):(start + len)], collapse = "") %in% c(...)
  }
  vowel <- function(ch) ch %in% METAPHONE_VOWELS
  add_p <- function(s) primary <<- substr(paste0(primary, s), 1, max(nchar(primary), max_len))
  add_a <- function(s) alternate <<- substr(paste0(alternate, s), 1, max(nchar(alternate), max_len))
  add <- function(p, a = p) {
    add_p(p)
    add_a(a)
  }
  germanic_start <- has(0, 4, "VAN ", "VON ") || has(0, 3, "SCH")
  slavo <- grepl("W|K|CZ|WITZ", value)

  handle_c <- function(i) {
    c0 <- if (has(i, 4, "CHIA")) TRUE
      else if (i <= 1 || vowel(at(i - 2)) || !has(i - 1, 3, "ACH")) FALSE
      else !(at(i + 2) %in% c("I", "E")) || has(i - 2, 6, "BACHER", "MACHER")
    if (c0) {
      add("K")
      return(i + 2)
    }
    if (i == 0 && has(i, 6, "CAESAR")) {
      add("S")
      return(i + 2)
    }
    if (has(i, 2, "CH")) {
      if (i > 0 && has(i, 4, "CHAE")) {
        add("K", "X")
        return(i + 2)
      }
      ch0 <- i == 0 && (has(i + 1, 5, "HARAC", "HARIS") || has(i + 1, 3, "HOR", "HYM", "HIA", "HEM")) &&
        !has(0, 5, "CHORE")
      ch1 <- germanic_start || has(i - 2, 6, "ORCHES", "ARCHIT", "ORCHID") || (i >= 2 && has(i + 2, 1, "T", "S")) ||
        ((has(i - 1, 1, "A", "O", "U", "E") || i == 0) &&
          (has(i + 2, 1, "L", "R", "N", "M", "B", "H", "F", "V", "W", " ") || i + 1 == n - 1))
      if (ch0 || ch1) add("K")
      else if (i > 0) { if (has(0, 2, "MC")) add("K") else add("X", "K") }
      else add("X")
      return(i + 2)
    }
    if (has(i, 2, "CZ") && !has(i - 2, 4, "WICZ")) {
      add("S", "X")
      return(i + 2)
    }
    if (has(i + 1, 3, "CIA")) {
      add("X")
      return(i + 3)
    }
    if (has(i, 2, "CC") && !(i == 1 && at(0) == "M")) {
      if (has(i + 2, 1, "I", "E", "H") && !has(i + 2, 2, "HU")) {
        if ((i == 1 && at(i - 1) == "A") || has(i - 1, 5, "UCCEE", "UCCES")) add("KS") else add("X")
        return(i + 3)
      }
      add("K")
      return(i + 2)
    }
    if (has(i, 2, "CK", "CG", "CQ")) {
      add("K")
      return(i + 2)
    }
    if (has(i, 2, "CI", "CE", "CY")) {
      if (has(i, 3, "CIO", "CIE", "CIA")) add("S", "X") else add("S")
      return(i + 2)
    }
    add("K")
    if (has(i + 1, 2, " C", " Q", " G")) i + 3
    else if (has(i + 1, 1, "C", "K", "Q") && !has(i + 1, 2, "CE", "CI")) i + 2
    else i + 1
  }

  handle_g <- function(i) {
    if (at(i + 1) == "H") {
      if (i > 0 && !vowel(at(i - 1))) {
        add("K")
      } else if (i == 0) {
        if (at(i + 2) == "I") add("J") else add("K")
      } else if ((i > 1 && has(i - 2, 1, "B", "H", "D")) || (i > 2 && has(i - 3, 1, "B", "H", "D")) ||
        (i > 3 && has(i - 4, 1, "B", "H"))) {
        # Parker's rule: "hugh"
      } else if (i > 2 && at(i - 1) == "U" && has(i - 3, 1, "C", "G", "L", "R", "T")) {
        add("F")
      } else if (i > 0 && at(i - 1) != "I") {
        add("K")
      }
      return(i + 2)
    }
    if (at(i + 1) == "N") {
      if (i == 1 && vowel(at(0)) && !slavo) add("KN", "N")
      else if (!has(i + 2, 2, "EY") && at(i + 1) != "Y" && !slavo) add("N", "KN")
      else add("KN")
      return(i + 2)
    }
    if (has(i + 1, 2, "LI") && !slavo) {
      add("KL", "L")
      return(i + 2)
    }
    if (i == 0 && (at(i + 1) == "Y" || has(i + 1, 2, "ES", "EP", "EB", "EL", "EY", "IB", "IL", "IN", "IE", "EI", "ER"))) {
      add("K", "J")
      return(i + 2)
    }
    if ((has(i + 1, 2, "ER") || at(i + 1) == "Y") && !has(0, 6, "DANGER", "RANGER", "MANGER") &&
      !has(i - 1, 1, "E", "I") && !has(i - 1, 3, "RGY", "OGY")) {
      add("K", "J")
      return(i + 2)
    }
    if (has(i + 1, 1, "E", "I", "Y") || has(i - 1, 4, "AGGI", "OGGI")) {
      if (germanic_start || has(i + 1, 2, "ET")) add("K")
      else if (has(i + 1, 3, "IER")) add("J")
      else add("J", "K")
      return(i + 2)
    }
    add("K")
    if (at(i + 1) == "G") i + 2 else i + 1
  }

  handle_j <- function(i) {
    if (has(i, 4, "JOSE") || has(0, 4, "SAN ")) {
      if ((i == 0 && at(i + 4) == " ") || n == 4 || has(0, 4, "SAN ")) add("H") else add("J", "H")
      return(i + 1)
    }
    if (i == 0 && !has(i, 4, "JOSE")) add("J", "A")
    else if (vowel(at(i - 1)) && !slavo && at(i + 1) %in% c("A", "O")) add("J", "H")
    else if (i == n - 1) add("J", " ")
    else if (!has(i + 1, 1, "L", "T", "K", "S", "N", "M", "B", "Z") && !has(i - 1, 1, "S", "K", "L")) add("J")
    if (at(i + 1) == "J") i + 2 else i + 1
  }

  handle_s <- function(i) {
    if (has(i - 1, 3, "ISL", "YSL")) return(i + 1)
    if (i == 0 && has(i, 5, "SUGAR")) {
      add("X", "S")
      return(i + 1)
    }
    if (has(i, 2, "SH")) {
      if (has(i + 1, 4, "HEIM", "HOEK", "HOLM", "HOLZ")) add("S") else add("X")
      return(i + 2)
    }
    if (has(i, 3, "SIO", "SIA") || has(i, 4, "SIAN")) {
      if (slavo) add("S") else add("S", "X")
      return(i + 3)
    }
    if ((i == 0 && has(i + 1, 1, "M", "N", "L", "W")) || has(i + 1, 1, "Z")) {
      add("S", "X")
      return(if (has(i + 1, 1, "Z")) i + 2 else i + 1)
    }
    if (has(i, 2, "SC")) {
      if (at(i + 2) == "H") {
        if (has(i + 3, 2, "OO", "ER", "EN", "UY", "ED", "EM")) {
          if (has(i + 3, 2, "ER", "EN")) add("X", "SK") else add("SK")
        } else if (i == 0 && !vowel(at(3)) && at(3) != "W") {
          add("X", "S")
        } else {
          add("X")
        }
      } else if (has(i + 2, 1, "I", "E", "Y")) {
        add("S")
      } else {
        add("SK")
      }
      return(i + 3)
    }
    if (i == n - 1 && has(i - 2, 2, "AI", "OI")) add_a("S") else add("S")
    if (has(i + 1, 1, "S", "Z")) i + 2 else i + 1
  }

  handle_t <- function(i) {
    if (has(i, 4, "TION") || has(i, 3, "TIA", "TCH")) {
      add("X")
      return(i + 3)
    }
    if (has(i, 2, "TH") || has(i, 3, "TTH")) {
      if (has(i + 2, 2, "OM", "AM") || germanic_start) add("T") else add("0", "T")
      return(i + 2)
    }
    add("T")
    if (has(i + 1, 1, "T", "D")) i + 2 else i + 1
  }

  handle_w <- function(i) {
    if (has(i, 2, "WR")) {
      add("R")
      return(i + 2)
    }
    if (i == 0 && (vowel(at(i + 1)) || has(i, 2, "WH"))) {
      if (vowel(at(i + 1))) add("A", "F") else add("A")
      return(i + 1)
    }
    if ((i == n - 1 && vowel(at(i - 1))) || has(i - 1, 5, "EWSKI", "EWSKY", "OWSKI", "OWSKY") || has(0, 3, "SCH")) {
      add_a("F")
      return(i + 1)
    }
    if (has(i, 4, "WICZ", "WITZ")) {
      add("TS", "FX")
      return(i + 4)
    }
    i + 1
  }

  # Doubled letters are read once.
  skip_double <- function(i, letter) if (at(i + 1) == letter) i + 2 else i + 1

  i <- if (has(0, 2, "GN", "KN", "PN", "WR", "PS")) 1 else 0
  while (!(nchar(primary) >= max_len && nchar(alternate) >= max_len) && i <= n - 1) {
    ch <- chars[i + 1]
    i <- switch(EXPR = ch,
      A = , E = , I = , O = , U = , Y = {
        if (i == 0) add("A")
        i + 1
      },
      B = { add("P"); skip_double(i, "B") },
      "\u00c7" = { add("S"); i + 1 },
      C = handle_c(i),
      D = {
        if (has(i, 2, "DG")) {
          if (has(i + 2, 1, "I", "E", "Y")) { add("J"); i + 3 } else { add("TK"); i + 2 }
        } else if (has(i, 2, "DT", "DD")) { add("T"); i + 2 } else { add("T"); i + 1 }
      },
      F = { add("F"); skip_double(i, "F") },
      G = handle_g(i),
      H = if ((i == 0 || vowel(at(i - 1))) && vowel(at(i + 1))) { add("H"); i + 2 } else i + 1,
      J = handle_j(i),
      K = { add("K"); skip_double(i, "K") },
      L = {
        if (at(i + 1) == "L") {
          l0 <- (i == n - 3 && has(i - 1, 4, "ILLO", "ILLA", "ALLE")) ||
            ((has(n - 2, 2, "AS", "OS") || has(n - 1, 1, "A", "O")) && has(i - 1, 4, "ALLE"))
          if (l0) add_p("L") else add("L")
          i + 2
        } else { add("L"); i + 1 }
      },
      M = {
        add("M")
        m0 <- at(i + 1) == "M" || (has(i - 1, 3, "UMB") && (i + 1 == n - 1 || has(i + 2, 2, "ER")))
        if (m0) i + 2 else i + 1
      },
      N = { add("N"); skip_double(i, "N") },
      "\u00d1" = { add("N"); i + 1 },
      P = if (at(i + 1) == "H") { add("F"); i + 2 } else { add("P"); if (has(i + 1, 1, "P", "B")) i + 2 else i + 1 },
      Q = { add("K"); skip_double(i, "Q") },
      R = {
        if (i == n - 1 && !slavo && has(i - 2, 2, "IE") && i >= 4 && !has(i - 4, 2, "ME", "MA")) add_a("R") else add("R")
        skip_double(i, "R")
      },
      S = handle_s(i),
      T = handle_t(i),
      V = { add("F"); skip_double(i, "V") },
      W = handle_w(i),
      X = {
        if (i == 0) { add("S"); i + 1 } else {
          if (!(i == n - 1 && (has(i - 3, 3, "IAU", "EAU") || has(i - 2, 2, "AU", "OU")))) add("KS")
          if (has(i + 1, 1, "C", "X")) i + 2 else i + 1
        }
      },
      Z = {
        if (at(i + 1) == "H") { add("J"); i + 2 } else {
          if (has(i + 1, 2, "ZO", "ZI", "ZA") || (slavo && i > 0 && at(i - 1) != "T")) add("S", "TS") else add("S")
          skip_double(i, "Z")
        }
      },
      i + 1
    )
  }
  primary
}
