# d[i, name, by = g] := value on data frames, under R's rules (dta-parser ADR 0027).

test_that(":= makes a column on the rows i selects; NA selects no row", {
  d <- tibble::tibble(age = c(25L, 41L, NA, 37L), g = c(1, 1, 2, 2))
  d[age > 35, older] := TRUE
  expect_identical(d$older, c(NA, TRUE, NA, TRUE))
  d[c(2, 4), k] := "x"
  expect_identical(d$k, c(NA, "x", NA, "x"))
  d[, n, by = g] := .N
  expect_identical(d$n, c(2L, 2L, 2L, 2L))
  d[age > 0, nth, by = g] := seq_len(.N)
  expect_identical(d$nth, c(1L, 2L, NA, 1L))
  d[, m, by = g] := mean(age, na.rm = TRUE)
  expect_identical(d$m, c(33, 33, 37, 37))
  d[, inf] := 1 / (age - age)
  expect_identical(d$inf, c(Inf, Inf, NA, Inf))
  expect_s3_class(d, "tbl_df")
  df <- data.frame(x = 1:3)
  df[x > 1, y] := x * 2
  expect_identical(df, data.frame(x = 1:3, y = c(NA, 4, 6)))
  l <- list(d = df)
  l$d[, z] := 0
  expect_named(l$d, c("x", "y", "z"))
})

test_that("a column widens only as far as its new values need, keeping its attributes", {
  d <- tibble::tibble(x = structure(c(1L, 2L), label = "X", labels = c(one = 1)), b = c(NA, NA))
  d[1, x] := 5
  expect_identical(d$x, structure(c(5L, 2L), label = "X", labels = c(one = 1)))
  d[1, x] := 0.5
  expect_identical(d$x, structure(c(0.5, 2), label = "X", labels = c(one = 1)))
  d[2, b] := 1
  expect_identical(d$b, c(NA, 1L))
  d[1, b] := 2.5
  expect_identical(d$b, c(2.5, 1))
  # .a to .z keep their letter, which only a double holds.
  d <- tibble::tibble(x = c(1L, 2L))
  d[2, x] := tagged_na("d")
  expect_identical(na_tag(d$x), c(NA, "d"))
  d <- tibble::tibble(x = c(1L, 2L))
  d[1, x] := NaN
  expect_identical(d$x, c(NaN, 2))
})

test_that("a factor column takes labels, never codes", {
  d <- tibble::tibble(region = factor(c("North", "South", "East"), levels = c("North", "South", "East")))
  d[region == "East", region] := "South"
  expect_identical(as.character(d$region), c("North", "South", "South"))
  expect_identical(levels(d$region), c("North", "South", "East"))
  # A factor value matches by label, whatever its codes.
  d[1, region] := factor("East")
  expect_identical(as.character(d$region), c("East", "South", "South"))
  d[1, region] := NA
  expect_identical(as.character(d$region), c(NA, "South", "South"))
  expect_error(d[1, region] := "Sout", "\"Sout\" is not a level of region")
  expect_error(d[1, region] := 2, "region is a factor; give a label")
  d[, copy] := region
  expect_identical(d$copy, d$region)
})

test_that("by groups as R does: NA and every tagged NA one group, NaN another", {
  a <- tagged_na("a")
  b <- tagged_na("b")
  d <- tibble::tibble(g = c(1, NA, a, b, NA, a, NaN), x = 1:7)
  d[, n, by = g] := .N
  expect_identical(d$n, c(1L, 5L, 5L, 5L, 5L, 5L, 1L))
  # dplyr groups the same way.
  skip_if_not_installed("dplyr")
  expect_identical(d$n, dplyr::mutate(d, n = dplyr::n(), .by = g)$n)
})

test_that("by = .(g, missing_rank(g)) puts NA, NaN and each tagged NA apart", {
  a <- tagged_na("a")
  b <- tagged_na("b")
  d <- tibble::tibble(g = c(1, NA, a, b, NA, a, NaN), x = 1:7)
  d[, n, by = .(g, missing_rank(g))] := .N
  expect_identical(d$n, c(1L, 2L, 2L, 1L, 2L, 2L, 1L))
  d[, s, by = .(g, missing_rank(g))] := sum(x)
  expect_identical(d$s, c(1L, 7L, 9L, 4L, 7L, 9L, 7L))
  # i that drops the tagged rows, and one that keeps them.
  d[x != 3 & x != 6, m, by = .(g, missing_rank(g))] := .N
  expect_identical(d$m, c(1L, 2L, NA, 1L, 2L, NA, 1L))
  d[x > 2, k, by = .(g, missing_rank(g))] := .N
  expect_identical(d$k, c(NA, NA, 2L, 1L, 1L, 2L, 1L))
  # Two columns, with NA and tagged NAs in both.
  z <- tagged_na("z")
  d <- tibble::tibble(g = c(NA, a, z, NA, a, z, NA, a), h = c(a, a, NA, NA, a, NA, a, z))
  d[, n, by = .(g, missing_rank(g), h, missing_rank(h))] := .N
  expect_identical(d$n, c(2L, 2L, 2L, 1L, 2L, 2L, 2L, 1L))
})

test_that("by with missing_rank() matches counts by each value's text, among many rows", {
  key <- function(v) ifelse(is.nan(v), "NaN", ifelse(is.na(v), paste0("NA", na_tag(v)), format(v)))
  set.seed(1)
  n <- 4000
  id <- sample(200, n, TRUE)
  g <- sample(1:3, n, TRUE) + 0
  gone <- runif(n) < 0.2
  g[gone] <- sample(c(NA, NaN, tagged_na(c("a", "q"))), sum(gone), TRUE)
  d <- tibble::tibble(id = id, g = g)
  d[, n, by = .(id, g, missing_rank(g))] := .N
  expect_identical(d$n, as.integer(ave(seq_len(n), id, key(g), FUN = length)))
})

test_that("by takes names, a variable holding names, and expressions", {
  d <- tibble::tibble(g = c(1, 1, 2), h = c("a", "b", "b"))
  d[, n1, by = c("g", "h")] := .N
  vars <- "h"
  d[, n2, by = vars] := .N
  d[, n3, by = .(g > 1)] := .N
  expect_identical(d$n1, c(1L, 1L, 1L))
  expect_identical(d$n2, c(1L, 2L, 2L))
  expect_identical(d$n3, c(2L, 2L, 1L))
  expect_error(d[, n4, by = .(1:2)] := .N, "by `1:2` gives 2 values for 3 rows")
  expect_error(d[, n4, by = 1] := .N, "by takes column names")
})

test_that("a colon_equals() method gets by as column names, or a list with an expression", {
  # dtatools' method for dibbles takes `by` as column names.
  seen <- NULL
  registerS3method("colon_equals", "by_probe", function(x, i, name, value, by, env) {
    seen <<- by
    x
  }, envir = asNamespace("datakit"))
  d <- structure(list(g = 1, h = 2), class = c("by_probe", "data.frame"), row.names = 1L)
  d[, n, by = g] := 1
  expect_identical(seen, "g")
  d[, n, by = .(g, h)] := 1
  expect_identical(seen, c("g", "h"))
  d[, n, by = c("g", "h")] := 1
  expect_identical(seen, c("g", "h"))
  d[, n, by = .(g, missing_rank(g))] := 1
  expect_identical(seen, list(quote(g), quote(missing_rank(g))))
})

test_that("i picking no rows leaves an existing column alone", {
  d <- tibble::tibble(x = 1:2)
  d[x > 5, x] := stop("not evaluated")
  expect_identical(d$x, 1:2)
  d[x > 5, y] := "a"
  expect_identical(d$y, c(NA_character_, NA_character_))
  d[NULL, x] := 9L
  expect_identical(d$x, 1:2)
})

test_that("NULL drops a column, and other misuse is an error", {
  d <- tibble::tibble(x = 1:2, g = c(1, 2))
  d[, x] := NULL
  expect_named(d, "g")
  expect_error(d[1, g] := NULL, "NULL drops the whole column")
  expect_error(d[, g, by = g] := 1, "cannot change g, a by column")
  expect_error(d[, y, by = "h"] := 1, "no column h to group by")
  expect_error(d[1] := 1, "write d\\[i, name\\] := value")
  expect_error(y := 1, "write d\\[i, name\\] := value")
  v <- 1:2
  expect_error(v[1, x] := 1, "needs a data frame")
  dt <- structure(list(a = 1), class = c("data.table", "data.frame"), row.names = 1L)
  expect_error(dt[1, a] := 2, "use its own")
})
