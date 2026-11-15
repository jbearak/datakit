# Damaged files give an R error, never a crash (plan 0001, "Dropped": the
# hand-made damaged-file and fuzz suites are replaced by this).

fixture <- function(...) testthat::test_path("fixtures", "parquet", ...)

bytes_of <- function(f) readBin(f, "raw", file.size(f))

# Every read of `bytes` (whole, a window, info), as a raw vector and as a
# file: an error or a value, never anything else.
reads <- function(bytes) {
  p <- tempfile(fileext = ".parquet")
  on.exit(unlink(p))
  writeBin(bytes, p)
  for (src in list(bytes, p)) {
    for (call in list(
      function() read_parquet(src, int64 = "character", timestamps = "truncate"),
      function() read_parquet(src, skip = 3, n_max = 5),
      function() read_parquet_info(src)
    )) {
      res <- tryCatch(suppressWarnings(call()), error = function(e) e)
      expect_true(inherits(res, "error") || is.list(res))
    }
  }
}

test_that("truncated, garbage and cut-footer files are R errors", {
  files <- c(fixture("legacy", c("r_types.parquet", "r_rows_zstd.parquet", "ts_types.parquet")),
             fixture("fixtures", c("pyarrow_small_pages.parquet", "pyarrow_delta.parquet", "polars_zstd.parquet")))
  for (f in files) {
    b <- bytes_of(f)
    n <- length(b)
    expect_error(read_parquet(b[seq_len(n %/% 2)]), "not a Parquet file", info = basename(f))
    # PAR1 at both ends, garbage between.
    garbage <- c(charToRaw("PAR1"), as.raw(seq_len(n - 8) %% 251), charToRaw("PAR1"))
    expect_error(read_parquet(garbage), info = basename(f))
    # The footer's last bytes cut out, the length and magic kept.
    cut <- c(b[seq_len(n - 40)], b[(n - 7):n])
    expect_error(read_parquet(cut), info = basename(f))
    # A footer length larger than the file.
    long <- b
    long[(n - 7):(n - 4)] <- as.raw(c(0xff, 0xff, 0xff, 0x7f))
    expect_error(read_parquet(long), info = basename(f))
    reads(b[seq_len(n - 9)])
    # Bytes changed in the data pages, at a few places each.
    set.seed(n)
    for (k in 1:6) {
      d <- b
      at <- sample(5:(n %/% 2), 8)
      d[at] <- as.raw(sample(0:255, 8))
      reads(d)
    }
  }
  expect_error(read_parquet(raw(11)), "shorter than 12 bytes")
})
