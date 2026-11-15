# Row windows (plan 0001, "Row windows"): with the file's offset index,
# a window fetches only the pages that hold its rows, and the dictionary
# page; without one, the whole column chunks of the row groups that hold
# them. `bytes` is what the reader read from the file, counted by its
# source.

fixture <- function(...) testthat::test_path("fixtures", "parquet", ...)

fetched <- function(f, col, skip, n_max) datakit:::parquet_read(normalizePath(f), col, skip, n_max)$bytes

test_that("an indexed file fetches only the window's pages", {
  # Two row groups of ten pages of 100 rows, with an offset index
  # (arrow-rs's writer; src/rust/read.rs's tests make it).
  f <- fixture("pages.parquet")
  groups <- read_parquet_info(f)$row_groups
  expect_identical(groups$rows, c(1000, 1000))
  x <- read_parquet(f)
  expect_identical(read_parquet(f, skip = 1234, n_max = 3), x[1235:1237, ])
  for (col in c("i", "x", "s")) {
    # The footer and the offset index alone.
    footer <- fetched(f, col, 0, 0)
    page <- fetched(f, col, 1001, 1) - footer
    group <- fetched(f, col, 1000, 1000) - footer
    expect_gt(page, 0)
    # A row's page is a tenth of its row group's column chunk, which a
    # whole read of the row group fetches; s's dictionary page is most of
    # its chunk.
    expect_lt(page, if (col == "s") group else group / 4, label = paste(col, "one row's bytes"))
    # The next row is on the same page; rows in two row groups fetch
    # from both.
    expect_identical(fetched(f, col, 1050, 20) - footer, page, info = col)
    expect_gt(fetched(f, col, 1099, 2) - footer, page)
    expect_gt(fetched(f, col, 999, 2) - footer, page)
  }
  # Several columns: the sum of their pages.
  one <- vapply(c("i", "x"), function(col) fetched(f, col, 1001, 1) - fetched(f, col, 0, 0), 0)
  both <- fetched(f, c("i", "x"), 1001, 1) - fetched(f, c("i", "x"), 0, 0)
  expect_identical(both, sum(one))
})

test_that("a file without an offset index fetches the row groups' column chunks", {
  # polars, one row group, no offset index: a window of one row reads the
  # whole chunk, as a whole read does.
  f <- fixture("fixtures", "polars_default.parquet")
  expect_identical(read_parquet_info(f)$row_groups$rows, 600)
  expect_identical(fetched(f, "i64", 5, 1), fetched(f, "i64", 0, 600))
  expect_gt(fetched(f, "i64", 5, 1), fetched(f, "i64", 0, 0))
})
