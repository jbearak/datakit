# Threads for read_parquet() (plan 0001, "Not decided here"): whole-file
# reads of the four files dta-parser's plans measured, at 1, 2, 4 and 8
# threads, warm (median of `calls` calls after the first, in each of
# `procs` fresh processes) with wall and CPU time. Plan 0007's rule
# (dta-parser) picks the count: each thread added must make the read
# faster by at least half of what one thread does alone, and CPU time
# must stay within 1.15 times one thread's.
#
#   Rscript tools/threads.R LIB [BENCH_DIR]
#
# LIB is the library this datakit is installed in; BENCH_DIR holds the
# Parquet files (default /private/tmp/claude-501/pq-bench/ours).
args <- commandArgs(TRUE)
lib <- args[1]
dir <- if (length(args) > 1) args[2] else "/private/tmp/claude-501/pq-bench/ours"
files <- c("dhs-tajikistan-2017-wm.parquet", "nsfg-2002_FemResp.parquet", "groups.parquet", "long.parquet")
threads <- c(1, 2, 4, 8)
procs <- 3
calls <- 12

one <- function(file, n) {
  code <- sprintf('
    library(datakit, lib.loc = %s)
    options(datakit.threads = %d)
    p <- %s
    invisible(read_parquet(p))
    t <- replicate(%d, { invisible(gc()); a <- proc.time(); invisible(read_parquet(p)); b <- proc.time() - a
                         c(b[["elapsed"]], b[["user.self"]] + b[["sys.self"]]) })
    cat(apply(t, 1, median), "\\n")', deparse(lib), n, deparse(file.path(dir, file)), calls)
  script <- tempfile(fileext = ".R")
  writeLines(code, script)
  out <- system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = TRUE, stderr = FALSE)
  as.numeric(strsplit(trimws(utils::tail(out, 1)), " ")[[1]])
}

cat("load average:", system("sysctl -n vm.loadavg 2>/dev/null || cat /proc/loadavg", intern = TRUE), "\n")
rows <- list()
for (f in files) {
  for (n in threads) {
    r <- sapply(seq_len(procs), function(i) one(f, n))
    rows[[length(rows) + 1]] <- data.frame(file = f, threads = n, wall = median(r[1, ]), cpu = median(r[2, ]))
  }
}
res <- do.call(rbind, rows)
res$speedup <- ave(res$wall, res$file, FUN = function(w) w[1] / w)
res$cpu_ratio <- ave(res$cpu, res$file, FUN = function(c) c / c[1])
# Each step's gain per thread added, in threads' worth of work.
res$gain_per_thread <- ave(seq_len(nrow(res)), res$file, FUN = function(i) {
  s <- res$speedup[i]
  n <- res$threads[i]
  c(NA, diff(s) / diff(n))
})
res$passes <- with(res, threads == 1 | (gain_per_thread >= 0.5 & cpu_ratio <= 1.15))
print(res, digits = 3, row.names = FALSE)
cat("load average:", system("sysctl -n vm.loadavg 2>/dev/null || cat /proc/loadavg", intern = TRUE), "\n")
