#' Read a Parquet file
#'
#' `read_parquet()` reads a Parquet file into a tibble, with the column
#' types `dtaparser::read_dta()` gives a `.dta` file, through arrow-rs
#' (the Apache Arrow project's Rust `parquet` crate). arrow and
#' nanoparquet also export a `read_parquet()`; where either is attached
#' after datakit, call `datakit::read_parquet()`.
#'
#' A file datakit wrote keeps what the data frame had: value and variable
#' labels, display formats, `.a` to `.z`, factor levels, time zones, the
#' data label and notes. They travel in the file's `dta` metadata entry
#' (see dta-parser's `docs/parquet.md`), which other tools ignore. Files
#' from other tools read as plain Parquet.
#'
#' @param file Path to a Parquet file, or a raw vector holding a whole
#'   file.
#' @param col_select Columns to read: a character vector of names, or a
#'   tidyselect expression such as `starts_with("v")`. All columns when
#'   `NULL`. Columns come back in the order selected. An unknown name is
#'   an error that lists the file's columns.
#' @param skip Rows to skip at the start.
#' @param n_max The most rows to read; `Inf` for all. Only the row groups
#'   that hold the rows wanted are read, and within them, when the file
#'   has an offset index (as files datakit, pyarrow with
#'   `write_page_index` and polars write do), only the pages that do.
#' @param factors Whether columns with value labels become factors, as in
#'   `dtaparser::read_dta()`. A factor cannot hold `.a` to `.z`, so the
#'   default keeps the numbers. A categorical holding `.a` to `.z` stays a
#'   labelled double either way.
#' @param int64 How to return 64-bit integer columns, signed or not, and
#'   unsigned 32-bit ones: `"double"` (the default; a value a double cannot
#'   hold exactly is an error naming the column and row), `"integer64"`
#'   (bit64's class, every value exact; an unsigned value of 2^63 or more
#'   is an error) or `"character"`, every digit kept.
#' @param timestamps What to do with nanosecond timestamps that are not a
#'   whole number of microseconds: `"error"` (the default) or
#'   `"truncate"`, which drops the nanoseconds below a microsecond.
#' @param warn_extended_missing Whether to warn when `factors = TRUE`
#'   turns `.a` to `.z` into plain `NA`.
#' @return A tibble, with these column types:
#'
#'   | Parquet | R |
#'   |---|---|
#'   | INT32 (INT(8), INT(16) or none), BOOLEAN | integer, logical |
#'   | unsigned 8 and 16 bits | integer |
#'   | INT64, unsigned 32 and 64 bits | double; see `int64` |
#'   | FLOAT, DOUBLE | double |
#'   | DECIMAL | double, the nearest to each value; a value with more than 15 significant digits, which a double cannot give back, is an error naming the column and row |
#'   | DATE | `Date` |
#'   | TIMESTAMP, INT96 | `POSIXct`, in the zone the file names, else UTC |
#'   | TIME | `difftime` in seconds |
#'   | STRING, ENUM, JSON | character |
#'   | BYTE_ARRAY, FIXED_LEN_BYTE_ARRAY, UUID | a list of raw vectors (`NULL` for null) |
#'   | a categorical datakit wrote | factor, ordered if it was |
#'   | a categorical holding `.a` to `.z` (DOUBLE level numbers, which TypeScript's datakit wrote) | [`datakit_labelled`][datakit_labelled] double, whatever `factors` says |
#'   | a dictionary of strings in `ARROW:schema` (an arrow factor, a pandas `category`, a polars `Categorical`) | factor, unordered |
#'
#'   Every missing value is `NA`. In doubles `.a` to `.z` are tagged NAs
#'   that keep their letter ([na_tag()]); a double NaN stays NaN. A column
#'   with value labels is a [`datakit_labelled`][datakit_labelled], which
#'   is also a `haven_labelled`; one written as a byte, int or long that
#'   holds `.a` to `.z` in the rows read is a double. Columns carry their
#'   variable label as attribute `label` and their display format as
#'   `format`; the tibble carries the data label as `label` and the notes
#'   as `notes`.
#'
#'   Text is ordinary R strings: a column stored with a dictionary, as
#'   most text is, makes one R string per distinct value of each row
#'   group, other text one per row.
#'
#'   A time zone comes from the `dta` entry, else from the `ARROW:schema`
#'   entry that arrow, pyarrow and polars write, else is UTC. An INT96
#'   timestamp, which has no zone, is in UTC, as pyarrow reads it.
#'
#'   A dictionary of strings in `ARROW:schema`, with no levels in the
#'   `dta` entry, is a factor whose levels are the distinct values of the
#'   rows read, in the order they first appear: another window of rows can
#'   give other levels, and reading every row gives them all; a level no
#'   row holds is not among them. `factors` does not apply to these. A
#'   dictionary of another type reads as its values' type.
#'
#'   A categorical holding `.a` to `.z` is written as DOUBLE level
#'   numbers, 1 for the first level, with tagged NaNs for the letters. A
#'   factor cannot hold the letters, so it reads as a labelled double: the
#'   numbers 1 to k, `.a` to `.z` as tagged NAs, `labels` from its value
#'   label set (the levels, and any labels on letters), and its attribute
#'   `label_set` the set's name. A value that is not a level number (a
#'   fraction, a number past the levels) is `NA`, with one warning per call
#'   naming the column and the first such row read.
#'
#'   Not read, each an error naming the column: nested columns (lists,
#'   maps, structs), which `col_select` can leave out; FLOAT16 and
#'   INTERVAL. Files compressed with brotli or the Hadoop framing of LZ4
#'   are not read either.
#' @section Threads: One thread decodes the file's column chunks while R's
#'   own makes the text: on the files measured, more decoding threads cost
#'   more CPU time than the time they saved was worth. The option
#'   `datakit.threads`, or else the environment variable `DTA_THREADS`,
#'   sets the number of decoding threads instead; under `R CMD check`'s
#'   `_R_CHECK_LIMIT_CORES_` it is at most 2.
#' @seealso [read_parquet_info()] for the columns and their types without
#'   the data.
#' @examples
#' path <- system.file("extdata", "smoking.parquet", package = "datakit")
#' x <- read_parquet(path)
#' x$smoker
#' na_tag(x$smoker)
#' read_parquet(path, col_select = c("id", "region"), skip = 1)
#' @export
read_parquet <- function(file, col_select = NULL, skip = 0, n_max = Inf, factors = FALSE, int64 = "double",
                         timestamps = "error", warn_extended_missing = TRUE) {
  if (!is.numeric(skip) || length(skip) != 1 || is.na(skip) || skip < 0) stop("skip must be a number >= 0", call. = FALSE)
  if (!is.numeric(n_max) || length(n_max) != 1 || is.na(n_max) || n_max < 0) stop("n_max must be a number >= 0", call. = FALSE)
  if (!rlang::is_bool(factors)) stop("factors must be TRUE or FALSE", call. = FALSE)
  if (!rlang::is_bool(warn_extended_missing)) stop("warn_extended_missing must be TRUE or FALSE", call. = FALSE)
  int64 <- one_of(int64, c("double", "integer64", "character"), "int64")
  timestamps <- one_of(timestamps, c("error", "truncate"), "timestamps")
  if (int64 == "integer64") rlang::check_installed("bit64", "to read 64-bit integers as integer64")
  file <- parquet_source(file)
  cols <- parquet_selection(rlang::enquo(col_select), file)
  res <- parquet_read(file, cols, skip, n_max, int64, timestamps)
  for (w in res$warnings) warning(w, call. = FALSE)
  values <- res$columns
  names(values) <- res$names
  if (factors) {
    lost <- character()
    for (i in seq_along(values)) {
      x <- values[[i]]
      # A categorical holding .a to .z stays a labelled double: a factor
      # would lose the letters.
      if (!inherits(x, "datakit_labelled") || res$letter_levels[i]) next
      labels <- attr(x, "labels", exact = TRUE)
      if (!any(!is.na(labels))) next
      codes <- vctrs::vec_data(x)
      if (warn_extended_missing && any(!is.na(na_tag(as.double(codes))))) lost <- c(lost, names(values)[i])
      values[[i]] <- labelled_factor(codes, labels, attr(x, "label", exact = TRUE), res$integer[[i]])
    }
    if (length(lost)) warn_lost(lost)
  }
  out <- tibble::new_tibble(values, nrow = res$rows)
  attr(out, "label") <- res$label
  attr(out, "notes") <- if (length(res$notes)) res$notes
  out
}

#' Describe a Parquet file without reading its data
#'
#' Reads only the file's footer: its size, row groups, and for each
#' column the Parquet type, the R type [read_parquet()] gives it, and what
#' the `dta` metadata entry says about it.
#'
#' @inheritParams read_parquet
#' @return A list:
#'
#'   - `rows`: the number of rows.
#'   - `row_groups`: a tibble with `rows`, `compressed_bytes` and
#'     `uncompressed_bytes` of each row group.
#'   - `created_by`: the writer the file names, or `NULL`.
#'   - `compression`: the codecs its column chunks use, such as `"zstd"`.
#'   - `label` and `notes`: the data label (or `NULL`) and the notes.
#'   - `columns`: a tibble with one row per column: `name`; `role`
#'     (`"data"`, or `"nested"` for a list, map or group, which is not
#'     read); `r_type`, the class `read_parquet()` returns with its default
#'     arguments (`NA` for a column it does not read); `physical_type` and
#'     `logical_type`, Parquet's; `label`, the variable label;
#'     `value_labels`, the name of its value label set; and `storage` and
#'     `logical`, the storage type (`"byte"`, `"int"`, `"long"`,
#'     `"float"`) or the date or time (`"date"`, `"timestamp"`) of a
#'     column written as DOUBLE because it holds `.a` to `.z`. `logical` is
#'     `"categorical"` for a categorical, whether written as text or, when
#'     it holds `.a` to `.z`, as DOUBLE level numbers.
#'   - `key_value`: a tibble of every key-value entry in the footer,
#'     `key` and `value` (as text, `NA` for an entry with no value): the
#'     `dta` profile, `ARROW:schema` and any other writer's entries.
#' @seealso [read_parquet()].
#' @examples
#' path <- system.file("extdata", "smoking.parquet", package = "datakit")
#' info <- read_parquet_info(path)
#' info$rows
#' info$columns[, c("name", "r_type", "physical_type", "logical_type")]
#' @export
read_parquet_info <- function(file) {
  info <- .Call(C_dk_parquet_info, parquet_source(file))
  for (w in info$warnings) warning(w, call. = FALSE)
  list(
    rows = info$rows,
    row_groups = tibble::new_tibble(info$row_groups, nrow = length(info$row_groups$rows)),
    created_by = info$created_by,
    compression = info$compression,
    label = info$label,
    notes = info$notes,
    columns = tibble::new_tibble(info$columns, nrow = length(info$columns$name)),
    key_value = tibble::new_tibble(info$key_value, nrow = length(info$key_value$key))
  )
}

# The reader's result: list(columns, names, label, notes, warnings,
# integer, rows, letter_levels, bytes), `bytes` the bytes read from the
# file, for the tests of row windows.
parquet_read <- function(file, cols, skip = 0, n_max = Inf, int64 = "double", timestamps = "error") {
  options <- c(match(int64, c("double", "integer64", "character")) - 1L, as.integer(timestamps == "truncate"),
               parquet_threads())
  .Call(C_dk_parquet_read, file, cols, floor(skip), floor(n_max), options)
}

# Threads: the option datakit.threads, else DTA_THREADS, else 0 (the
# reader's rule); and at most 2 under R CMD check's _R_CHECK_LIMIT_CORES_.
parquet_threads <- function() {
  n <- suppressWarnings(as.integer(getOption("datakit.threads", Sys.getenv("DTA_THREADS"))))
  if (length(n) != 1 || is.na(n) || n < 1) n <- 0L
  limit <- Sys.getenv("_R_CHECK_LIMIT_CORES_")
  c(n, if (nzchar(limit) && toupper(limit) != "FALSE") 2L else 0L)
}

# The file to read: a raw vector as it is, or the full path of a file
# that exists.
parquet_source <- function(file) {
  if (is.raw(file)) return(file)
  if (!is.character(file) || length(file) != 1 || is.na(file)) stop("file must be a path or a raw vector", call. = FALSE)
  normalizePath(file, mustWork = TRUE)
}

# NULL for every column, or the names selected. Names given as text go
# straight to the reader, which names the file's columns if one is
# unknown; any other selection is a tidyselect expression over the
# file's columns, read from its footer first.
parquet_selection <- function(select, file) {
  if (rlang::quo_is_null(select)) return(NULL)
  expr <- rlang::quo_get_expr(select)
  if (is.character(expr)) return(unique(expr))
  if (rlang::is_call(expr, "c") && length(expr) > 1 && all(vapply(as.list(expr)[-1], is.character, NA))) {
    return(unique(unlist(as.list(expr)[-1])))
  }
  # A variable holding names, as in col_select = cols, goes through
  # all_of() unless a column has the variable's name: the reader checks
  # that, so the footer is read once.
  if (rlang::is_symbol(expr)) {
    value <- tryCatch(rlang::eval_tidy(select), error = function(e) NULL)
    if (is.character(value) && !anyNA(value)) return(structure(unique(value), prefer = rlang::as_string(expr)))
  }
  names <- .Call(C_dk_parquet_info, file)$columns$name
  picked <- tryCatch(
    tidyselect::eval_select(select, stats::setNames(as.list(seq_along(names)), names)),
    vctrs_error_subscript_oob = function(e) {
      shown <- paste0("\"", utils::head(names, 20), "\"", collapse = ", ")
      if (length(names) > 20) shown <- paste(shown, "and", length(names) - 20, "more")
      stop(conditionMessage(e), "\nThe file's columns are ", shown, ".", call. = FALSE)
    }
  )
  names[unname(picked)]
}

one_of <- function(x, choices, what) {
  if (!is.character(x) || length(x) != 1 || !(x %in% choices)) {
    stop(what, " must be ", paste0("\"", choices[-length(choices)], "\"", collapse = ", "), " or \"",
         choices[length(choices)], "\"", call. = FALSE)
  }
  x
}

# A factor from labelled codes, as dtaparser's read_dta(factors = TRUE)
# makes it: levels in order of value, labelled codes by their text and
# other values by as.character() (of the integer when `integer`, the
# column being a byte, int or long, though the codes are double when they
# hold .a to .z); repeated texts are one level. Missing values, labelled
# or not, are NA.
labelled_factor <- function(x, labels, label, integer) {
  labels <- labels[!is.na(labels)]
  values <- sort(unique(c(unname(labels), as.double(unique(x[!is.na(x)])))))
  text <- if (integer) as.character(as.integer(values)) else as.character(values)
  text[match(labels, values)] <- names(labels)
  levels <- unique(text)
  out <- match(text, levels)[match(x, values)]
  attr(out, "levels") <- levels
  class(out) <- "factor"
  attr(out, "label") <- label
  out
}

# One warning naming the columns whose factors lost .a to .z.
warn_lost <- function(cols) {
  shown <- paste0("`", utils::head(cols, 5), "`")
  if (length(cols) > 5) shown <- c(shown, paste(length(cols) - 5, "more"))
  if (length(shown) > 1) shown <- paste(paste(shown[-length(shown)], collapse = ", "), "and", shown[length(shown)])
  rlang::warn(
    paste0("Extended missing values (.a to .z) in ", shown, " are plain NA in their factors; ",
           "read with factors = FALSE to keep them, or warn_extended_missing = FALSE to silence this."),
    class = c("datakit_extended_missing", "dtaparser_extended_missing")
  )
}
