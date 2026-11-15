# The legacy fixtures (fixtures/parquet/legacy, from dta-parser's
# compat/parquet/legacy): files old R and TypeScript datakit wrote, with
# what old datakit 3.1.0 read from each (<name>.read.rds) and what pyarrow
# read (expected/<name>.json). The reader must give the same, bit for bit
# so that .a to .z keep their letters, except that labelled columns are
# datakit's class (plan 0001, decision 3).

legacy <- function(...) testthat::test_path("fixtures", "parquet", "legacy", ...)

# A reading old datakit made, with dtaparser's labelled class as datakit's.
relabel <- function(x) {
  if (is.data.frame(x)) {
    x[] <- lapply(x, relabel)
  } else if (inherits(x, "dtaparser_labelled")) {
    class(x) <- c("datakit_labelled", "haven_labelled", "vctrs_vctr", typeof(x))
  }
  x
}

as_now <- function(readings) {
  types <- readings$info$columns$r_type
  readings$info$columns$r_type[types %in% "dtaparser_labelled"] <- "datakit_labelled"
  for (k in setdiff(names(readings), "info")) {
    if (!is.null(readings[[k]]$value)) readings[[k]]$value <- relabel(readings[[k]]$value)
  }
  readings
}

test_that("the legacy fixtures read as old datakit read them", {
  source(legacy("readings.R"), local = TRUE)
  files <- Sys.glob(legacy("*.parquet"))
  expect_length(files, 13)
  for (f in files) {
    name <- sub("\\.parquet$", "", basename(f))
    now <- legacy_readings(f)
    then <- as_now(readRDS(legacy(paste0(name, ".read.rds"))))
    expect_identical(names(now), names(then))
    for (k in names(then)) {
      expect(identical(now[[k]], then[[k]], num.eq = FALSE, single.NA = FALSE),
             paste0(name, ": the ", k, " reading differs"))
    }
  }
})

# pyarrow's reading: a NaN is "NaN:" and its bits in hexadecimal, so .a
# to .z keep their letters.
test_that("the legacy fixtures read as pyarrow reads them", {
  skip_if_not_installed("jsonlite")
  bits <- function(x) {
    b <- rev(as.character(writeBin(x, raw(), size = 8, endian = "little")))
    paste0("NaN:", paste(b, collapse = ""))
  }
  for (f in Sys.glob(legacy("*.parquet"))) {
    name <- sub("\\.parquet$", "", basename(f))
    expected <- jsonlite::fromJSON(legacy("expected", paste0(name, ".json")), simplifyVector = FALSE)
    x <- read_parquet(f, int64 = "character", timestamps = "truncate")
    for (spec in expected$columns) {
      v <- x[[spec$name]]
      if (!is.double(v) || inherits(v, c("POSIXct", "Date"))) next
      want <- vapply(spec$values, function(w) if (is.null(w)) "null" else if (is.character(w)) tolower(w) else sprintf("%.17g", w), "")
      got <- vapply(vctrs::vec_data(v), function(d) {
        if (is.na(d) && identical(bits(d), bits(NA_real_)) && !is.nan(d)) "null" else if (is.nan(d) || is.na(d)) tolower(bits(d)) else sprintf("%.17g", d)
      }, "")
      # A null and NA are one; any other NaN keeps its bits.
      expect_identical(got[want != "null"], want[want != "null"], info = paste(name, spec$name))
    }
  }
})
