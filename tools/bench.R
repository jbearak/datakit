# The measurement plan 0001's PR 3 gates on: read_parquet() of the four
# reference files, whole, five columns and 1,000 rows, by old datakit
# 3.1.0 and this datakit.
#
#   Rscript tools/bench.R OLD_LIB NEW_LIB [BENCH_DIR] [PROCESSES] [CALLS]
#
# Each case runs in `PROCESSES` fresh R processes per datakit (5 by
# default), old and new alternating. A process times the first call
# (wall and CPU), then `CALLS` calls more (12 by default), each after a
# gc() that is not timed, and reports their median: the warm time.
# Reported: the median over the processes of each. Gate: a whole-file
# warm median of the new datakit more than 1.25 times old datakit's.
# Not part of the package.

args <- commandArgs(TRUE)
old_lib <- args[1]
new_lib <- args[2]
bench <- if (length(args) > 2) args[3] else "/private/tmp/claude-501/pq-bench/ours"
procs <- if (length(args) > 3) as.integer(args[4]) else 5L
calls <- if (length(args) > 4) as.integer(args[5]) else 12L
files <- c(dhs = "dhs-tajikistan-2017-wm.parquet", nsfg = "nsfg-2002_FemResp.parquet",
           groups = "groups.parquet", long = "long.parquet")
cases <- c("whole", "5 columns", "1,000 rows")

child <- '
args <- commandArgs(TRUE)
library(datakit, lib.loc = args[1])
p <- args[2]
case <- args[3]
calls <- as.integer(args[4])
info <- read_parquet_info(p)
cols <- info$columns$name
read <- switch(case,
  "whole" = function() read_parquet(p),
  "5 columns" = { pick <- cols[unique(round(seq(1, length(cols), length.out = 5)))]; function() read_parquet(p, col_select = pick) },
  "1,000 rows" = { skip <- floor(info$rows / 2); function() read_parquet(p, skip = skip, n_max = 1000) })
time <- function() {
  a <- proc.time()
  x <- read()
  b <- proc.time() - a
  c(wall = b[["elapsed"]], cpu = b[["user.self"]] + b[["sys.self"]])
}
first <- time()
warm <- replicate(calls, { invisible(gc()); time() })
cat(first, apply(warm, 1, median), "\\n")
'
script <- tempfile(fileext = ".R")
writeLines(child, script)

run <- function(lib, file, case) {
  out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), shQuote(lib), shQuote(file.path(bench, file)),
                                                        shQuote(case), calls), stdout = TRUE, stderr = FALSE)
  as.numeric(strsplit(trimws(utils::tail(out, 1)), " +")[[1]])
}

load <- function() trimws(system("sysctl -n vm.loadavg 2>/dev/null || cat /proc/loadavg", intern = TRUE))
cat("load average at the start:", load(), "\n")
rows <- list()
for (f in names(files)) {
  for (case in cases) {
    r <- list(old = NULL, new = NULL)
    for (i in seq_len(procs)) {
      order <- if (i %% 2) c("old", "new") else c("new", "old")
      for (which in order) r[[which]] <- rbind(r[[which]], run(if (which == "old") old_lib else new_lib, files[[f]], case))
    }
    for (which in c("old", "new")) {
      m <- apply(r[[which]], 2, stats::median)
      rows[[length(rows) + 1]] <- data.frame(file = f, case = case, datakit = which, first_wall = m[1], first_cpu = m[2],
                                             warm_wall = m[3], warm_cpu = m[4])
    }
  }
}
cat("load average at the end:", load(), "\n\n")
res <- do.call(rbind, rows)
rownames(res) <- NULL
print(res, digits = 3)
old <- res[res$datakit == "old", ]
new <- res[res$datakit == "new", ]
ratio <- data.frame(file = old$file, case = old$case, first_wall = new$first_wall / old$first_wall,
                    first_cpu = new$first_cpu / old$first_cpu, warm_wall = new$warm_wall / old$warm_wall,
                    warm_cpu = new$warm_cpu / old$warm_cpu)
cat("\nnew / old:\n")
print(ratio, digits = 3)
gate <- ratio[ratio$case == "whole" & ratio$warm_wall > 1.25, ]
cat("\nGate (whole-file warm wall > 1.25 x old):", if (nrow(gate)) paste("FAILS on", paste(gate$file, collapse = ", ")) else "passes", "\n")
slower <- ratio[ratio$warm_wall > 1 | ratio$first_wall > 1, ]
cat("Cases where new is slower (warm or first call):\n")
print(slower, digits = 3)
