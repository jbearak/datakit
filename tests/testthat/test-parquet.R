# read_parquet() and read_parquet_info(), ported from dta-parser's
# r/datakit/tests/testthat/test-parquet.R. The tests there that write a
# file with save_parquet() wait for the writer (plan 0001, PR 4); those
# that can read a fixture instead do so here.

fixture <- function(...) testthat::test_path("fixtures", "parquet", ...)

needs_writer <- function() skip("needs save_parquet(), which plan 0001's PR 4 adds")

test_that("every .dta fixture round-trips exactly", needs_writer())
test_that("labels, letters, dates, factors and notes round-trip exactly", needs_writer())
test_that("dates and times a DATE or TIMESTAMP cannot hold exactly are written as numbers", needs_writer())
test_that("a long string column, mostly distinct, round-trips with threads and small row groups", needs_writer())
test_that("factors = TRUE does what it does for read_dta", needs_writer())
test_that("save_parquet honours storage attributes and checks their values", needs_writer())
test_that("missing_letters = FALSE writes .a to .z as nulls", needs_writer())
test_that("save_parquet's errors name the column", needs_writer())
test_that("arrow reads save_parquet's files, .a to .z as tagged NAs", needs_writer())
test_that("nanoparquet reads save_parquet's files", needs_writer())
test_that("save_parquet writes a categorical holding .a to .z back as labelled numbers", needs_writer())

test_that("row windows are the rows of the whole read", {
  for (f in fixture("legacy", c("r_rows_zstd.parquet", "ts_rows_lz4_raw.parquet", "r_types.parquet"))) {
    x <- read_parquet(f)
    for (w in list(c(0, 2), c(1, 3), c(4, Inf), c(299, 2), c(499, 300), c(1199, 10), c(0, 0), c(5000, 1))) {
      got <- read_parquet(f, skip = w[1], n_max = w[2])
      rows <- seq_len(nrow(x))
      rows <- rows[rows > w[1]][seq_len(min(w[2], max(nrow(x) - w[1], 0)))]
      expect_identical(nrow(got), length(rows))
      for (n in names(x)) {
        if (is.factor(x[[n]])) {
          expect_identical(got[[n]], x[[n]][rows], info = paste(basename(f), n, w))
        } else {
          # A byte, int or long column written as DOUBLE for .a to .z is
          # integers again in a window without letters.
          data <- function(v) if (is.integer(v) || is.double(v)) as.double(vctrs::vec_data(v)) else vctrs::vec_data(v)
          expect_identical(data(got[[n]]), data(x[[n]])[rows], info = paste(basename(f), n, w))
        }
      }
    }
  }
})

test_that("col_select takes names and tidyselect, in the order given", {
  p <- fixture("legacy", "r_types.parquet")
  expect_identical(names(read_parquet(p, col_select = c("word", "id"))), c("word", "id"))
  expect_identical(names(read_parquet(p, col_select = "flag")), "flag")
  expect_identical(names(read_parquet(p, col_select = c(day, id))), c("day", "id"))
  expect_identical(names(read_parquet(p, col_select = tidyselect::starts_with("when"))), c("when", "when_utc", "when_letters"))
  wanted <- c("score", "id")
  expect_identical(names(read_parquet(p, col_select = wanted)), c("score", "id"))
  # As tidyselect does, a column named like the variable wins.
  day <- c("id", "score")
  expect_identical(names(read_parquet(p, col_select = day)), "day")
  expect_error(read_parquet(p, col_select = c("id", "nope")), "column \"nope\" is not in the file; its columns are \"id\", \"score\", \"yn1\"")
  expect_error(read_parquet(p, col_select = c(id, nope)), "columns are \"id\", \"score\", \"yn1\"")
  expect_identical(ncol(read_parquet(p, col_select = character())), 0L)
  expect_identical(nrow(read_parquet(p, col_select = character())), 8L)
})

test_that("read_parquet_info describes the file without reading it", {
  p <- fixture("legacy", "r_rows_zstd.parquet")
  info <- read_parquet_info(p)
  expect_identical(info$rows, 1200)
  expect_true(length(info$row_groups$rows) > 1)
  expect_identical(sum(info$row_groups$rows), 1200)
  expect_true(all(info$row_groups$compressed_bytes > 0))
  expect_match(info$created_by, "^dta-parquet")
  expect_identical(info$compression, "zstd")
  cols <- info$columns
  expect_identical(cols$role, rep("data", nrow(cols)))
  expect_identical(read_parquet_info(readBin(p, "raw", file.size(p)))$columns, cols)
  kv <- info$key_value
  expect_identical(names(kv), c("key", "value"))
  expect_true(all(c("dta", "ARROW:schema") %in% kv$key))
  types <- read_parquet_info(fixture("legacy", "r_types.parquet"))
  expect_identical(types$label, attr(read_parquet(fixture("legacy", "r_types.parquet")), "label"))
  expect_identical(types$columns$r_type[types$columns$name == "score"], "datakit_labelled")
})

test_that("read_parquet_info lists another writer's key-value entries", {
  kv <- read_parquet_info(fixture("fixtures", "pyarrow_default.parquet"))$key_value
  expect_true("ARROW:schema" %in% kv$key)
  expect_false("dta" %in% kv$key)
  expect_type(kv$value, "character")
})

test_that("a raw vector reads as the file does", {
  p <- fixture("legacy", "r_types.parquet")
  expect_identical(read_parquet(readBin(p, "raw", file.size(p))), read_parquet(p))
  expect_error(read_parquet(raw(0)), "not a Parquet file")
})

test_that("int64 columns read as doubles, integer64 or text", {
  skip_if_not_installed("bit64")
  p <- fixture("legacy", "r_edges.parquet")
  expect_identical(read_parquet_info(p)$columns$physical_type, "INT64")
  expect_error(read_parquet(p), "row 1 cannot be held exactly as a double; read with int64 = \"integer64\" or int64 = \"character\"")
  big <- read_parquet(p, int64 = "integer64")$big
  expect_s3_class(big, "integer64")
  expect_identical(as.character(big[1]), "9007199254740993")
  expect_identical(read_parquet(p, int64 = "character")$big[1], "9007199254740993")
})

test_that("read_parquet checks its arguments", {
  p <- fixture("legacy", "r_types.parquet")
  expect_error(read_parquet(p, int64 = "big"), "int64 must be \"double\", \"integer64\" or \"character\"")
  expect_error(read_parquet(p, timestamps = "round"), "timestamps must be \"error\" or \"truncate\"")
  expect_error(read_parquet(p, skip = -1), "skip must be a number >= 0")
  expect_error(read_parquet(p, n_max = NA), "n_max must be a number >= 0")
  expect_error(read_parquet(p, factors = NA), "factors must be TRUE or FALSE")
  # Dropped in plan 0001: decimals read as doubles, nested columns are errors.
  expect_error(read_parquet(p, decimal = "character"), "unused argument")
  expect_error(read_parquet(p, nested = "skip"), "unused argument")
  expect_error(read_parquet(file.path(tempdir(), "no-such-file.parquet")))
  expect_error(read_parquet(1), "file must be a path or a raw vector")
})

# ---- files other tools wrote: values against pyarrow's reading of them

per_second <- c(s = 1, ms = 1e3, us = 1e6, ns = 1e9)

# The unit in an Arrow type such as "timestamp[ns, tz=UTC]" or "time64[us]".
arrow_unit <- function(arrow_type) sub("^[a-z0-9]+\\[([a-z]+).*$", "\\1", arrow_type)

# INT64 and unsigned 32- and 64-bit columns: read as numbers by default
# and as text with int64 = "character".
text_kind <- function(arrow_type) grepl("^(int64|uint32|uint64)", arrow_type)

# The significant digits of a decimal written as text.
significant_digits <- function(text) nchar(sub("0+$", "", sub("^0+", "", gsub("[-.]", "", text))))

# Integers in the JSON of 16 digits or more are read as text and worked
# on here as digits: jsonlite and as.numeric() would round them.
read_expected <- function(path) {
  json <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  json <- gsub("(?<=[,\\[:])(-?[0-9]{16,})(?=[,\\]}])", "\"\\1\"", json, perl = TRUE)
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

# Half of the digits of an even number.
half_digits <- function(d) {
  digits <- as.integer(strsplit(d, "", fixed = TRUE)[[1]])
  carry <- 0L
  for (i in seq_along(digits)) {
    v <- carry * 10L + digits[i]
    digits[i] <- v %/% 2L
    carry <- v %% 2L
  }
  sub("^0+(?=.)", "", paste(digits, collapse = ""), perl = TRUE)
}

# Whether the integer written as text is a double exactly: its odd part
# is at most 2^53.
exact_double <- function(text) {
  d <- sub("^-", "", text)
  while (nchar(d) > 16 || (nchar(d) == 16 && d > "9007199254740992")) {
    if (as.integer(substring(d, nchar(d))) %% 2L) return(FALSE)
    d <- half_digits(d)
  }
  TRUE
}

# A decimal of at most 15 significant digits as C's "%.14e" writes the
# nearest double to it: those digits. NA for zero.
decimal_e <- function(text) {
  parts <- strsplit(sub("^-", "", text), ".", fixed = TRUE)[[1]]
  digits <- paste(parts, collapse = "")
  lead <- nchar(sub("[1-9].*$", "", digits))
  if (lead == nchar(digits)) return(NA_character_)
  digits <- substr(paste0(substring(digits, lead + 1), strrep("0", 15)), 1, 15)
  exponent <- nchar(parts[1]) - lead - 1
  sprintf("%s%s.%se%s%02d", if (startsWith(text, "-")) "-" else "", substr(digits, 1, 1), substring(digits, 2),
          if (exponent < 0) "-" else "+", abs(exponent))
}

# Nanoseconds written as text, as whole microseconds (rounded down).
micros_of_nanos <- function(text) {
  d <- sub("^-", "", text)
  n <- nchar(d)
  q <- if (n > 3) as.numeric(substr(d, 1, n - 3)) else 0
  r <- if (n > 3) as.numeric(substring(d, n - 2)) else as.numeric(d)
  if (startsWith(text, "-")) -(q + (r > 0)) else q
}

# What read_parquet()'s error says of a value its defaults cannot hold, or
# NA if they hold it: an integer a double does not hold exactly, a decimal
# with more than 15 significant digits, and R's integer NA in an INT32.
too_wide <- function(v, arrow_type) {
  if (is.null(v)) return(NA_character_)
  if (startsWith(arrow_type, "decimal") && significant_digits(v) > 15) return("significant digits")
  if (is.character(v) && grepl("^(int64|uint32|uint64)$", arrow_type) && !exact_double(v)) {
    return("int64 = \"integer64\" or int64 = \"character\"")
  }
  if (arrow_type == "int32" && isTRUE(v == -2147483648)) return("cannot be held as an R integer")
  NA_character_
}

# The class read_parquet() gives a column of `arrow_type` (pyarrow's
# reading of it) with its default arguments. `logical` is the column's
# Parquet logical type: pyarrow reads an ENUM as binary, ours as text.
r_class <- function(arrow_type, logical = NA) {
  if (identical(logical, "ENUM")) return("character")
  if (grepl("^u?int(8|16)$", arrow_type) || arrow_type == "int32") return("integer")
  if (grepl("^(int64|uint32|uint64|float|double|decimal)", arrow_type)) return("numeric")
  if (arrow_type == "bool") return("logical")
  if (grepl("^dictionary<values=(large_)?string", arrow_type)) return("factor")
  if (startsWith(arrow_type, "dictionary<")) return(r_class(sub("^dictionary<values=([^,]+),.*$", "\\1", arrow_type)))
  if (grepl("string|arrow\\.json", arrow_type)) return("character")
  if (grepl("binary|arrow\\.uuid", arrow_type)) return("list")
  if (startsWith(arrow_type, "date32")) return("Date")
  if (startsWith(arrow_type, "timestamp")) return("POSIXct")
  if (startsWith(arrow_type, "time")) return("difftime")
  stop("unknown type ", arrow_type)
}

# A column's values as plain R values to compare with the expected JSON.
plain_values <- function(x, arrow_type) {
  if (startsWith(arrow_type, "timestamp[")) {
    # Nanoseconds come back to the microsecond (timestamps = "truncate").
    return(round(as.numeric(x) * min(per_second[[arrow_unit(arrow_type)]], 1e6)))
  }
  if (inherits(x, "difftime")) return(round(as.numeric(x, units = "secs") * per_second[[arrow_unit(arrow_type)]]))
  if (inherits(x, "Date")) return(as.numeric(x))
  if (is.factor(x)) return(as.character(x))
  x
}

same_value <- function(want, got, arrow_type) {
  if (is.null(want)) return(is.null(got) || (length(got) == 1 && is.na(got) && !is.nan(got)))
  if (identical(want, "NaN")) return(is.numeric(got) && is.nan(got))
  # Bytes; an ENUM, which pyarrow reads as binary, as the bytes of its text.
  if (is.list(want)) return(identical(as.integer(unlist(want)), as.integer(if (is.character(got)) charToRaw(got) else got)))
  if (is.null(got) || is.na(got)) return(FALSE)
  if (is.character(got)) {
    if (is.numeric(want)) want <- sprintf("%.0f", want)
    return(identical(enc2utf8(got), enc2utf8(want)))
  }
  if (startsWith(arrow_type, "timestamp[ns")) {
    want <- if (is.character(want)) micros_of_nanos(want) else floor(want / 1000)
  }
  # Decimals (at most 15 significant digits here) and integers of 16
  # digits or more are text in the JSON, compared as digits.
  if (is.character(want) && startsWith(arrow_type, "decimal")) {
    e <- decimal_e(want)
    return(if (is.na(e)) identical(got, 0) else identical(sprintf("%.14e", got), e))
  }
  if (is.character(want)) return(identical(sprintf("%.0f", got), want))
  if (is.numeric(want) && want == 0 && is.numeric(got)) return(got == 0 && (1 / want) == (1 / got))
  isTRUE(all.equal(want, got, tolerance = 0))
}

expect_fixture <- function(df, expected, rows, what, names = NULL) {
  for (spec in expected$columns) {
    if (!is.null(names) && !(spec$name %in% names)) next
    x <- df[[spec$name]]
    got <- plain_values(x, spec$arrow_type)
    want <- spec$values[rows]
    expect(length(got) == length(want), paste0(what, ": ", spec$name, " has ", length(got), " rows, not ", length(want)))
    bad <- which(!vapply(seq_along(want), function(i) {
      same_value(want[[i]], if (is.list(got)) got[[i]] else got[i], spec$arrow_type)
    }, NA))
    expect(!length(bad), paste0(what, ": ", spec$name, " row ", bad[1], " is ", format(got[bad[1]]), ", not ", format(want[[bad[1]]])))
    if (is.factor(x)) {
      # Levels from ARROW:schema are the values read, in order of first
      # appearance, and unordered.
      seen <- unique(as.character(x[!is.na(x)]))
      expect(identical(levels(x), seen) && !is.ordered(x), paste0(what, ": ", spec$name, "'s levels are not the values read in order"))
    }
  }
}

# Read rows skip + 1 to skip + n_max of fixture f and compare with
# pyarrow's reading: with the default arguments every column whose values
# they hold, the others as an error naming what keeps them or why not;
# and the INT64 and unsigned columns as text. `errors` holds too_wide() of
# each column's values.
check_fixture <- function(f, expected, info, errors, skip, n_max, what) {
  rows <- seq_len(expected$rows)
  rows <- rows[rows > skip][seq_len(min(n_max, max(expected$rows - skip, 0)))]
  logical <- stats::setNames(info$columns$logical_type, info$columns$name)
  wide <- vapply(errors, function(e) {
    e <- e[rows][!is.na(e[rows])]
    if (length(e)) e[[1]] else NA_character_
  }, "")
  names <- vapply(expected$columns, `[[`, "", "name")
  ok <- names[is.na(wide)]
  df <- read_parquet(f, col_select = ok, skip = skip, n_max = n_max, timestamps = "truncate")
  expect_identical(names(df), ok, info = what)
  for (spec in expected$columns[is.na(wide)]) {
    x <- df[[spec$name]]
    want <- r_class(spec$arrow_type, logical[[spec$name]])
    expect(inherits(x, want), paste0(what, ": ", spec$name, " is ", class(x)[1], ", not ", want))
    if (want == "POSIXct") {
      zone <- if (grepl("tz=", spec$arrow_type)) sub("^.*tz=([^]]+)\\]$", "\\1", spec$arrow_type) else "UTC"
      expect(identical(attr(x, "tzone"), zone), paste0(what, ": ", spec$name, " is in ", format(attr(x, "tzone")), ", not ", zone))
    }
    if (want == "difftime") expect(identical(units(x), "secs"), paste0(what, ": ", spec$name, " is not in seconds"))
  }
  expect_fixture(df, expected, rows, what, ok)
  for (k in which(!is.na(wide))) {
    expect_error(read_parquet(f, col_select = names[k], skip = skip, n_max = n_max, timestamps = "truncate"),
                 wide[[k]], fixed = TRUE, info = paste(what, names[k]))
  }
  text <- names[vapply(expected$columns, function(s) text_kind(s$arrow_type), NA)]
  if (length(text)) {
    df <- read_parquet(f, col_select = text, skip = skip, n_max = n_max, int64 = "character")
    for (n in text) expect(is.character(df[[n]]), paste0(what, ": ", n, " is not character with int64 = \"character\""))
    expect_fixture(df, expected, rows, paste(what, "as text"), text)
  }
}

# Fixtures this reader does not read, and why: brotli (plan 0001,
# "Dropped"); and Parquet2.jl's files, whose DECIMAL column has the
# logical type but not the older scale and precision fields, which
# arrow-rs requires to match (old datakit read them).
unread <- c(
  pyarrow_brotli = "compressed with brotli", parquet2_brotli = "DECIMAL logical type scale", fastparquet_int96_brotli = "compressed with brotli",
  parquet2_default = "DECIMAL logical type scale", parquet2_zstd_pages = "DECIMAL logical type scale"
)

test_that("files from pyarrow, polars, DuckDB, arrow, nanoparquet and others read as pyarrow reads them", {
  skip_if_not_installed("jsonlite")
  files <- Sys.glob(fixture("fixtures", "*.parquet"))
  expect_length(files, 23)
  for (f in files) {
    stem <- sub("\\.parquet$", "", basename(f))
    if (stem %in% names(unread)) {
      expect_error(read_parquet(f), unread[[stem]], fixed = TRUE, info = stem)
      next
    }
    expected <- read_expected(fixture("expected", paste0(stem, ".json")))
    info <- read_parquet_info(f)
    errors <- lapply(expected$columns, function(s) vapply(s$values, too_wide, "", s$arrow_type))
    check_fixture(f, expected, info, errors, 0, Inf, stem)
    for (w in list(c(0, 7), c(150, 101), c(599, 5), c(250, 300))) {
      what <- paste(stem, "rows", w[1] + 1, "to", min(w[1] + w[2], expected$rows))
      check_fixture(f, expected, info, errors, w[1], w[2], what)
    }
  }
})

test_that("files from other tools read the same on one thread and on four", {
  for (f in Sys.glob(fixture("fixtures", "*.parquet"))) {
    stem <- sub("\\.parquet$", "", basename(f))
    if (stem %in% names(unread)) next
    cols <- read_parquet_info(f)$columns
    ok <- cols$name[cols$role == "data" & !grepl("^(i32|dec|u64|big)", cols$name)]
    one <- with_options(list(datakit.threads = 1), read_parquet(f, col_select = ok, timestamps = "truncate", int64 = "character"))
    four <- with_options(list(datakit.threads = 4), read_parquet(f, col_select = ok, timestamps = "truncate", int64 = "character"))
    expect_identical(four, one, info = stem)
  }
})

test_that("read_parquet_info gives the R type of each Parquet type", {
  f <- fixture("fixtures", "pyarrow_types.parquet")
  cols <- read_parquet_info(f)$columns
  r_type <- stats::setNames(cols$r_type, cols$name)
  expect_identical(r_type[c("u8", "u16", "u32", "u64")], c(u8 = "integer", u16 = "integer", u32 = "double", u64 = "double"))
  expect_identical(unname(r_type[c("t_ms", "t_us", "t_ns")]), rep("difftime", 3))
  expect_identical(unname(r_type[c("dec9", "dec18", "dec38", "dec50")]), rep("double", 4))
  expect_identical(unname(r_type[c("fixed", "uid", "js", "icat", "stamp")]), c("list", "list", "character", "double", "POSIXct"))
  # The INT96 column.
  expect_identical(cols$physical_type[cols$name == "stamp"], "INT96")
  hy <- read_parquet_info(fixture("fixtures", "hyparquet_default.parquet"))$columns
  expect_identical(hy$r_type[hy$logical_type %in% "ENUM"], "character")
  pa <- read_parquet_info(fixture("fixtures", "pyarrow_default.parquet"))$columns
  expect_identical(pa$r_type[pa$name == "cat"], "factor")
})

test_that("a decimal with more than 15 significant digits is an error naming the column and row", {
  f <- fixture("fixtures", "pyarrow_types.parquet")
  expect_error(read_parquet(f, col_select = "dec38"),
               "column \"dec38\": the value -370370367037037036.7037037100 in row 1 has more than 15 significant digits, which a double cannot hold exactly",
               fixed = TRUE)
  expect_error(read_parquet(f, col_select = "dec38", skip = 4),
               "the value -365432095476543209.5476543272 in row 5 has more than 15 significant digits", fixed = TRUE)
  # Precision 15 or less: the nearest double.
  expect_identical(read_parquet(f, col_select = "dec9", n_max = 2)$dec9, c(-3000, -2987.63))
  # Precision 18, every value read with at most 15 significant digits.
  expect_identical(read_parquet(f, col_select = "dec18", n_max = 2)$dec18, c(-9000000000, -8990123456.7899))
})

test_that("unsigned integers read as integer, or with the INT64 rules", {
  skip_if_not_installed("bit64")
  f <- fixture("fixtures", "pyarrow_types.parquet")
  small <- read_parquet(f, col_select = c("u8", "u16", "u32"), n_max = 3)
  expect_identical(small$u8, 0:2)
  expect_identical(small$u16, c(0L, 109L, 218L))
  expect_identical(small$u32, c(0, 7158271, 14316542))
  expect_error(read_parquet(f, col_select = "u64"),
               "column \"u64\": the value 30740755617891237 in row 2 cannot be held exactly as a double; read with int64 = \"integer64\" or int64 = \"character\" to keep every digit",
               fixed = TRUE)
  expect_identical(read_parquet(f, col_select = "u64", n_max = 3, int64 = "character")$u64,
                   c("0", "30740755617891237", "61481511235782474"))
  expect_identical(read_parquet(f, col_select = "u64", n_max = 3, int64 = "integer64")$u64,
                   bit64::as.integer64(c("0", "30740755617891237", "61481511235782474")))
  expect_identical(read_parquet(f, col_select = "u32", n_max = 2, int64 = "character")$u32, c("0", "7158271"))
  # 2^63 and above: no integer64 holds it.
  expect_error(read_parquet(f, col_select = "u64", int64 = "integer64"),
               "column \"u64\": the value 9252967440985262337 in row 302 cannot be held exactly as a 64-bit integer; read with int64 = \"character\" to keep every digit",
               fixed = TRUE)
  big <- read_parquet(f, col_select = "u64", int64 = "character")$u64
  expect_identical(big[302], "9252967440985262337")
})

test_that("TIME reads as difftime in seconds, INT96 as POSIXct in UTC", {
  f <- fixture("fixtures", "pyarrow_types.parquet")
  x <- read_parquet(f, col_select = c("t_ms", "t_us", "t_ns", "stamp"), n_max = 2, timestamps = "truncate")
  expect_s3_class(x$t_ms, "difftime")
  expect_identical(units(x$t_ms), "secs")
  expect_identical(as.numeric(x$t_ms), c(0, 143.999))
  expect_identical(as.numeric(x$t_us), c(0, 143.999999))
  expect_equal(as.numeric(x$t_ns), c(0, 143.999999999), tolerance = 0)
  expect_s3_class(x$stamp, "POSIXct")
  expect_identical(attr(x$stamp, "tzone"), "UTC")
  # -98999999993 nanoseconds, truncated to the microsecond below.
  expect_identical(as.numeric(x$stamp), c(-100, -99))
})

test_that("a dictionary of strings in ARROW:schema is a factor with the levels read", {
  f <- fixture("fixtures", "pyarrow_default.parquet")
  whole <- read_parquet(f, col_select = "cat")$cat
  expect_s3_class(whole, "factor")
  expect_false(is.ordered(whole))
  expect_identical(levels(whole), c("low", "mid", "high"))
  # Another window, other levels: those of its rows, as they appear.
  part <- read_parquet(f, col_select = "cat", skip = 1, n_max = 2)$cat
  expect_identical(levels(part), c("mid", "high"))
  expect_identical(as.character(part), c("mid", "high"))
  expect_identical(levels(read_parquet(f, col_select = "cat", skip = 1, n_max = 3)$cat), c("mid", "high"))
  expect_identical(levels(read_parquet(f, col_select = "cat", skip = 4)$cat), c("mid", "high", "low"))
  # factors = TRUE is about value labels; it leaves these alone.
  expect_identical(read_parquet(f, col_select = "cat", factors = TRUE)$cat, whole)
  # A dictionary of integers reads as its values.
  ty <- fixture("fixtures", "pyarrow_types.parquet")
  expect_identical(read_parquet(ty, col_select = "icat", n_max = 3)$icat, c(0, 1000, 2000))
})

test_that("an arrow factor reads with the levels of its rows, not arrow's", {
  skip_if_not_installed("arrow")
  p <- tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(f = factor(c("a", "a", "z", NA), levels = c("z", "a", "unused"))), p)
  x <- read_parquet(p)$f
  expect_identical(levels(x), c("a", "z"))
  expect_identical(as.character(x), c("a", "a", "z", NA))
  expect_identical(levels(read_parquet(p, skip = 2)$f), "z")
  expect_identical(read_parquet_info(p)$columns$r_type, "factor")
})

test_that("a timestamp's zone comes from ARROW:schema when the profile has none", {
  f <- fixture("fixtures", "pyarrow_default.parquet")
  x <- read_parquet(f, col_select = c("ts_us_ny", "ts_ms", "ts_ns_local"), timestamps = "truncate", n_max = 2)
  expect_identical(attr(x$ts_us_ny, "tzone"), "America/New_York")
  expect_identical(attr(x$ts_ms, "tzone"), "UTC")
  # A local time, without zone: UTC.
  expect_identical(attr(x$ts_ns_local, "tzone"), "UTC")
  a <- read_parquet(fixture("fixtures", "arrow_r_default.parquet"), col_select = "when")
  expect_identical(attr(a$when, "tzone"), "Europe/Paris")
})

test_that("nanoseconds that are not whole microseconds are an error unless truncated", {
  f <- fixture("fixtures", "pyarrow_default.parquet")
  expect_error(read_parquet(f), "column \"ts_ns_local\": row 2 is 1000000007 nanoseconds, which is not a whole number of microseconds; read with timestamps = \"truncate\"")
  expect_s3_class(read_parquet(f, col_select = "ts_ns_local", timestamps = "truncate")$ts_ns_local, "POSIXct")
})

test_that("nested columns are named unless left out", {
  f <- fixture("fixtures", "pyarrow_nested.parquet")
  expect_error(read_parquet(f), "the file has nested columns, which are not read: .*select the columns wanted with col_select")
  expect_identical(names(read_parquet(f, col_select = c("name", "id"))), c("name", "id"))
  cols <- read_parquet_info(f)$columns
  expect_true(all(is.na(cols$r_type[cols$role == "nested"])))
  nested <- cols$name[cols$role == "nested"]
  expect_error(read_parquet(f, col_select = nested[1]), paste0("column \"", nested[1], "\" is nested"))
  expect_identical(names(read_parquet(f, col_select = !tidyselect::all_of(nested))), c("id", "name"))
})

# ---- categoricals holding .a to .z (plan 0022 in dta-parser)
#
# R cannot write one, so these fixtures were written by TypeScript's
# datakit (@jbearak/datakit 2.0.0, removed in dta-parser's ADR 0044; its
# script, fixtures/make-categorical-letters.js, is in dta-parser's commit
# 408c350). Each has `grade`, levels low < mid < high:
# categorical-letters.parquet holds low, .a, high, ., .z, mid;
# -bad.parquet holds low, .a | high, mid in two uncompressed row groups,
# with high's level number (the DOUBLE 3.0) changed to 1.5 in the second;
# -collision.parquet adds a column `other` labelled by a set named
# "grade" that does not fit the categorical.

letters_fixture <- function(name) fixture(paste0("categorical-letters", name, ".parquet"))

# grade as read_parquet() gives it: rows low, .a, high, ., .z, mid.
grade_read <- function(set = "grade") {
  x <- with_labels(c(1, tagged_na("a"), 3, NA, tagged_na("z"), 2), c(low = 1, mid = 2, high = 3))
  attr(x, "label_set") <- set
  x
}

test_that("a categorical holding .a to .z reads as a labelled double, factors or not", {
  p <- letters_fixture("")
  expect_no_warning(x <- read_parquet(p))
  expect_identical(x$grade, grade_read())
  expect_identical(na_tag(vctrs::vec_data(x$grade)), c(NA, "a", NA, NA, "z", NA))
  # factors = TRUE leaves it as it is, with no warning about lost letters.
  expect_no_warning(y <- read_parquet(p, factors = TRUE))
  expect_identical(y, x)
  expect_identical(read_parquet(p, skip = 2, n_max = 3)$grade, grade_read()[3:5])
  cols <- read_parquet_info(p)$columns
  expect_identical(cols$r_type, "datakit_labelled")
  expect_identical(cols$physical_type, "DOUBLE")
  expect_identical(cols$logical, "categorical")
  expect_identical(cols$value_labels, "grade")
})

test_that("a categorical without letters is a factor and its logical says categorical", {
  cols <- read_parquet_info(fixture("legacy", "r_types.parquet"))$columns
  expect_identical(cols$r_type[cols$name == "region"], "factor")
  expect_identical(cols$physical_type[cols$name == "region"], "BYTE_ARRAY")
  expect_identical(cols$logical[cols$name == "region"], "categorical")
})

test_that("a value that is not a level number is NA, with one warning per read", {
  p <- letters_fixture("-bad")
  # Rows 1 and 2 (low, .a) are in the first row group; row 3 holds 1.5.
  expect_no_warning(x <- read_parquet(p, n_max = 2))
  expect_identical(x$grade, grade_read()[1:2])
  for (round in 1:2) {
    expect_warning(y <- read_parquet(p, skip = 1), "column \"grade\": row 3 holds 1.5, which is not one of its 3 level numbers; it is read as NA", fixed = TRUE)
    expect_identical(y$grade, structure(with_labels(c(tagged_na("a"), NA, 2), c(low = 1, mid = 2, high = 3)),
                                        label_set = "grade"))
  }
  w <- character()
  withCallingHandlers(read_parquet(p, factors = TRUE), warning = function(c) {
    w <<- c(w, conditionMessage(c))
    invokeRestart("muffleWarning")
  })
  expect_length(w, 1)
})

test_that("a set that does not fit the categorical keeps its name for the column that uses it", {
  p <- letters_fixture("-collision")
  expect_no_warning(x <- read_parquet(p))
  expect_identical(x$grade, grade_read("grade_2"))
  expect_identical(attr(x$other, "labels"), c(yes = 1))
  cols <- read_parquet_info(p)$columns
  expect_identical(cols$value_labels, c("grade_2", "grade"))
  expect_identical(cols$logical, c("categorical", NA))
  # Read alone, the categorical makes the same name.
  expect_identical(read_parquet(p, col_select = "grade")$grade, grade_read("grade_2"))
  expect_identical(read_parquet(p, col_select = grade)$grade, grade_read("grade_2"))
})

test_that("labelled columns are datakit's class, which haven's functions read", {
  x <- read_parquet(fixture("legacy", "r_types.parquet"))
  expect_identical(class(x$score), c("datakit_labelled", "haven_labelled", "vctrs_vctr", "double"))
  expect_identical(class(x$yn2), c("datakit_labelled", "haven_labelled", "vctrs_vctr", "integer"))
  expect_true(inherits(x$score, "haven_labelled"))
  skip_if_not_installed("haven")
  expect_identical(haven::na_tag(x$score), na_tag(x$score))
  expect_s3_class(haven::as_factor(x$yn2), "factor")
})
