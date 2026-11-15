# AGENTS.md

datakit is an R package for data preparation: `d[i, name, by = g] :=
value`, labelled columns that keep tagged NAs (R's form of Stata's
`.a` to `.z`), and (from plan 0001's later steps) Parquet files read and written by
arrow-rs. It came out of the dta-parser repository
(github.com/jbearak/dta-parser), where its history and decisions before
2026-11-10 are. Plans live in `docs/plans/`, decisions in `docs/adr/`.

## Rules that override everything else

- Study code or docs only if its license permits.
- Copy open-source code only if its license allows, with credit.
- If you think you have found a bug in another project (haven, vctrs,
  arrow-rs, pyarrow or any other), read dta-parser's
  `docs/other-readers.md` first: the differences found so far were either
  fixed upstream already or defensible choices. Never file an issue, pull
  request or comment in another project without the user's approval of
  that specific report.
- Work only in this repository. Other repositories, dta-parser among
  them, may be read, and never pushed to.

## Publishing

Don't publish to CRAN, r-universe or any other registry.
