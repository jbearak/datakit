# The Raven sidecar (inst/raven/nse.toml) tells Raven, a language server
# and checker for R, that := evaluates i, by and value among d's columns,
# so it does not report the columns used there as undefined variables.

test_that("the Raven sidecar is installed and says what := evaluates", {
  path <- system.file("raven", "nse.toml", package = "datakit")
  expect_true(nzchar(path))
  skip_if_not_installed("RcppTOML")
  toml <- RcppTOML::parseTOML(path)
  expect_identical(toml$schema, 1L)
  expect_length(toml$operator, 1)
  expect_identical(toml$operator[[1]][c("name", "form", "masked_arguments")],
                   list(name = ":=", form = "subset-assign", masked_arguments = "by"))
  expect_null(toml$subset)
})

# Raven reads the sidecar from version 0.23.3. CI installs a release; on
# a machine without it, or with an older one, this is skipped.
raven_version <- function() {
  raven <- Sys.which("raven")
  if (!nzchar(raven)) return(NULL)
  out <- suppressWarnings(system2(raven, "--version", stdout = TRUE, stderr = TRUE))
  v <- regmatches(out, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", out))
  if (length(v)) package_version(v[[1]])
}

test_that("raven check finds no undefined columns inside :=, and a misspelt name outside it", {
  v <- raven_version()
  skip_if(is.null(v) || v < "0.23.3", "Raven 0.23.3 or later is not on PATH")
  dir <- tempfile("raven")
  dir.create(dir)
  script <- file.path(dir, "prepare.R")
  writeLines(c(
    "library(datakit)",
    "d <- data.frame(age = c(34, 36, NA), g = c(1, 1, 2))",
    "d[age > 35, older] := TRUE",
    "d[, n, by = g] := .N",
    "d[, m, by = .(g, missing_rank(g))] := .N",
    "print(agee)"
  ), script)
  # Raven finds datakit, and its sidecar, in R's library paths.
  old <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old), add = TRUE)
  out <- suppressWarnings(system2(Sys.which("raven"), c("check", "--no-config", "--workspace", shQuote(dir), shQuote(script)),
                                  stdout = TRUE, stderr = TRUE))
  undefined <- grep("is not defined", out, value = TRUE)
  expect_identical(sub(".*warning: ", "", undefined), "agee is not defined [undefined-variable]")
})
