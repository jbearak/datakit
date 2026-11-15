# The differential check of plan 0001 ("How the tests prove the same
# reads and writes"): every benchmark file, compat fixture and legacy
# fixture read by old datakit 3.1.0 and by this datakit, compared column
# by column: values (.a to .z by their bits), labels, variable labels,
# formats, factor levels, time zones, the data label and notes, and the
# warnings and errors. Only the labelled class may differ
# (dtaparser_labelled then, datakit_labelled now).
#
#   Rscript tools/differential.R OLD_LIB NEW_LIB [BENCH_DIR]
#
# Each read runs in a process of its own, which loads one datakit and
# writes a fingerprint of what it read: per column its type, class,
# attributes and an MD5 of its data's bytes. Not part of the package.

args <- commandArgs(TRUE)
old_lib <- args[1]
new_lib <- args[2]
bench <- if (length(args) > 2) args[3] else "/private/tmp/claude-501/pq-bench/ours"
here <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), ".."))
fixtures <- file.path(here, "tests", "testthat", "fixtures", "parquet")
files <- c(Sys.glob(file.path(bench, "*.parquet")), Sys.glob(file.path(fixtures, "fixtures", "*.parquet")),
           Sys.glob(file.path(fixtures, "legacy", "*.parquet")), Sys.glob(file.path(fixtures, "*.parquet")))

# What a process runs: read `file` with `opts`, fingerprint it.
reader <- '
args <- commandArgs(TRUE)
library(datakit, lib.loc = args[1])
opts <- eval(parse(text = args[3]))
md5 <- function(x) unname(tools::md5sum(bytes = serialize(x, NULL, xdr = FALSE)))
plain <- function(x) {
  if (inherits(x, "dtaparser_labelled")) class(x) <- c("datakit_labelled", "haven_labelled", "vctrs_vctr", typeof(x))
  x
}
print_of <- function(x) {
  a <- attributes(x)
  data <- x
  attributes(data) <- NULL
  if (is.character(data)) data <- enc2utf8(data[seq_along(data)])
  list(type = typeof(x), length = length(x), class = class(plain(x)),
       attributes = lapply(a[setdiff(names(a), "class")], function(v) if (is.double(v)) list(md5(v), names(v)) else v),
       data = md5(data), letters = if (is.double(data)) table(datakit::na_tag(data), useNA = "no") else NULL)
}
warnings <- character()
res <- tryCatch(withCallingHandlers(do.call(datakit::read_parquet, c(list(args[2]), opts)),
                                    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }),
                error = function(e) e)
out <- if (inherits(res, "error")) list(error = conditionMessage(res), warnings = warnings) else
  list(names = names(res), rows = nrow(res), label = attr(res, "label"), notes = attr(res, "notes"),
       warnings = warnings, columns = lapply(res, print_of))
saveRDS(out, args[4])
'
script <- tempfile(fileext = ".R")
writeLines(reader, script)

read_with <- function(lib, file, opts) {
  out <- tempfile(fileext = ".rds")
  log <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), shQuote(lib), shQuote(file), shQuote(opts), shQuote(out)),
                 stdout = TRUE, stderr = TRUE)
  if (!file.exists(out)) return(list(error = paste("the process failed:", paste(utils::tail(log, 5), collapse = " | "))))
  readRDS(out)
}

differences <- function(a, b) {
  if (!is.null(a$error) || !is.null(b$error)) {
    if (identical(a$error, b$error)) return(character())
    return(sprintf("error: old %s | new %s", format(a$error), format(b$error)))
  }
  out <- character()
  for (k in c("names", "rows", "label", "notes", "warnings")) {
    if (!identical(a[[k]], b[[k]])) out <- c(out, sprintf("%s: old %s | new %s", k, paste(format(a[[k]]), collapse = ", "), paste(format(b[[k]]), collapse = ", ")))
  }
  for (n in intersect(names(a$columns), names(b$columns))) {
    x <- a$columns[[n]]
    y <- b$columns[[n]]
    for (k in names(x)) if (!identical(x[[k]], y[[k]])) out <- c(out, sprintf("column %s: %s differs (old %s | new %s)", n, k,
                                                                           paste(format(unlist(x[[k]])), collapse = " "), paste(format(unlist(y[[k]])), collapse = " ")))
  }
  out
}

cat("old datakit:", old_lib, "\nnew datakit:", new_lib, "\n", length(files), "files\n\n")
total <- 0
for (f in files) {
  for (opts in c("list()", "list(factors = TRUE)", "list(int64 = 'character', timestamps = 'truncate')")) {
    if (opts != "list()" && file.size(f) > 1e8) next
    a <- read_with(old_lib, f, opts)
    b <- read_with(new_lib, f, opts)
    d <- differences(a, b)
    what <- sprintf("%s %s", sub(paste0(here, "/"), "", sub(paste0(bench, "/"), "bench/", f, fixed = TRUE), fixed = TRUE), opts)
    if (length(d)) {
      total <- total + 1
      cat("DIFFERS", what, "\n", paste0("  ", substr(d, 1, 400), "\n"), sep = "")
    } else {
      cat("same   ", what, if (!is.null(a$error)) paste("(both:", substr(a$error, 1, 120), ")"), "\n")
    }
  }
}
cat("\n", total, "readings differ\n")
