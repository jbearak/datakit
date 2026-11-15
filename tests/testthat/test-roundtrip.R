# Data datakit has changed, saved to a .dta file by one tool and read
# back by another, must mean what it meant: the same values, the same
# tagged NAs, value labels and variable labels. Every writer (haven,
# readstata13, dtaparser) saves the data, and every reader reads each
# file: nine pairs. A tool that is not installed is skipped.
#
# Each reader gives the data its own way (haven's and dtaparser's
# labelled classes, readstata13's attributes on the data frame), so
# each reading is put in one plain form first, `meaning()`, and that is
# compared with the data before it was saved.
#
# readstata13 writes less: each tagged NA (Stata's .a to .z) as `.`,
# and value labels only for factors, numbering their levels 1, 2, ...,
# so a labelled column's own codes cannot keep their labels. The files
# it writes keep values and variable labels; the test expects that.

WRITERS <- c("haven", "readstata13", "dtaparser")
READERS <- c("haven", "readstata13", "dtaparser")

# The data: made with datakit, then changed with :=.
changed_data <- function() {
  d <- tibble::tibble(
    id = c(1, 2, 3, 4, 5),
    smoker = with_labels(c(1, 0, 1, NA, 0),
                         c(No = 0, Yes = 1, "Don't know" = tagged_na("d")),
                         label = "Smokes daily"),
    kids = with_labels(c(0L, 2L, 1L, 3L, 98L), c(None = 0, Refused = tagged_na("r")),
                       label = "Number of children"),
    seen = as.Date(c("2024-01-15", "2024-02-01", NA, "2023-12-31", "2024-03-01")),
    town = c("Ames", "Bly", "", "Cody", "Dix")
  )
  d[id == 4, smoker] := "Don't know"
  d[id == 5, smoker] := tagged_na("z")
  d[kids == 98, kids] := "Refused"            # the integer codes become doubles
  d[id > 2, older] := 1
  d[, n, by = .(smoker, missing_rank(smoker))] := .N
  d
}

# Save `d` with `writer`.
write_with <- function(writer, d, path) {
  switch(writer,
    haven = haven::write_dta(d, path),
    dtaparser = dtaparser::save_dta(d, path),
    readstata13 = readstata13::save.dta13(for_readstata13(d), path, convert.factors = FALSE)
  )
  invisible(path)
}

# `d` as readstata13 takes it: plain columns, with the variable labels
# as an attribute of the data frame.
for_readstata13 <- function(d) {
  var_labels <- vapply(d, function(x) attr(x, "label", exact = TRUE) %||% "", "")
  out <- as.data.frame(lapply(d, function(x) if (is.character(x) || inherits(x, "Date")) x else as.double(vctrs::vec_data(x))))
  attr(out, "var.labels") <- unname(var_labels)
  out
}

# Read `path` with `reader`, in the plain form of meaning().
read_with <- function(reader, path) {
  switch(reader,
    haven = meaning(haven::read_dta(path)),
    dtaparser = meaning(dtaparser::read_dta(path)),
    readstata13 = readstata13_meaning(readstata13::read.dta13(path, convert.factors = FALSE, missing.type = TRUE))
  )
}

# A plain form of a data frame whose columns carry their labels as
# attributes (datakit's, haven's and dtaparser's way): for each column,
# its values as numbers or text, the tag of each tagged NA (`.` for a
# plain NA), its value labels keyed by code, and its variable label.
meaning <- function(d) {
  lapply(stats::setNames(names(d), names(d)), function(v) {
    x <- d[[v]]
    labels <- attr(x, "labels", exact = TRUE)
    plain_column(vctrs::vec_data(x), missing_tags(x), labels, attr(x, "label", exact = TRUE))
  })
}

missing_tags <- function(x) {
  if (!is.double(x)) return(ifelse(is.na(x), ".", NA_character_))
  tags <- na_tag(unclass(x))
  ifelse(!is.na(tags), tags, ifelse(is.na(x), ".", NA_character_))
}

# The same plain form, from readstata13's reading, which gives missing
# values' types in the "missing" attribute (0 for `.`, 1 to 26 for .a to
# .z) and labels in attributes of the data frame, with Stata's own
# numbers for labelled missing values.
readstata13_meaning <- function(d) {
  types <- attr(d, "missing")
  tables <- attr(d, "label.table")
  sets <- attr(d, "val.labels")
  var_labels <- attr(d, "var.labels")
  out <- lapply(seq_along(d), function(j) {
    x <- d[[j]]
    tags <- if (is.null(types[[j]])) {
      ifelse(is.na(x), ".", NA_character_)
    } else {
      ifelse(is.na(types[[j]]), NA_character_, c(".", letters)[types[[j]] + 1])
    }
    labels <- if (nzchar(sets[[j]])) {
      table <- tables[[sets[[j]]]]
      # A labelled missing value: Stata's number for .a to .z in a long.
      k <- table - 2147483621L
      codes <- ifelse(k >= 1 & k <= 26, tagged_na(letters[pmax(1, pmin(26, k))]), as.double(table))
      stats::setNames(codes, names(table))
    }
    label <- if (nzchar(var_labels[[j]])) var_labels[[j]]
    plain_column(x, tags, labels, label)
  })
  stats::setNames(out, names(d))
}

plain_column <- function(values, tags, labels, label) {
  if (is.numeric(values) || inherits(values, "Date")) values <- as.double(unclass(values))
  # Stata has no missing text: an empty string is what a reader gives.
  if (is.character(values)) values[is.na(values)] <- ""
  values[is.na(values)] <- NA
  key <- if (length(labels)) {
    tag <- na_tag(as.double(labels))
    ifelse(is.na(tag), format(as.double(labels)), paste0(".", tag))
  }
  list(values = values, tags = tags,
       labels = if (length(labels)) sort(stats::setNames(names(labels), key)),
       label = label)
}

# What readstata13 writes of `expected`: tagged NAs as `.`, and no value
# labels.
as_readstata13_writes <- function(expected) {
  lapply(expected, function(col) {
    col$tags[!is.na(col$tags)] <- "."
    col["labels"] <- list(NULL)
    col
  })
}

test_that("the data, changed by :=, is what the round trips must give", {
  d <- changed_data()
  expect_identical(na_tag(vctrs::vec_data(d$smoker)), c(NA, NA, NA, "d", "z"))
  expect_identical(na_tag(vctrs::vec_data(d$kids)), c(NA, NA, NA, NA, "r"))
  expect_identical(d$older, c(NA, NA, 1, 1, 1))
  expect_identical(d$n, c(2L, 1L, 2L, 1L, 1L))
})

for (writer in WRITERS) {
  for (reader in READERS) {
    test_that(paste0("saved by ", writer, " and read by ", reader, ", the data means the same"), {
      skip_if_not_installed(writer)
      skip_if_not_installed(reader)
      d <- changed_data()
      path <- write_with(writer, d, tempfile(fileext = ".dta"))
      expected <- meaning(d)
      if (writer == "readstata13") expected <- as_readstata13_writes(expected)
      expect_identical(read_with(reader, path), expected)
    })
  }
}
