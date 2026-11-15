# datakit

Data preparation in R. `d[i, name, by = g] := value` makes or changes a
column for the rows `i`, within groups `g`, so each line of a do-file
stays one line of R. Columns with value labels keep them, and keep
tagged NAs, R's form of Stata's extended missing values `.a` to `.z`,
whether or not haven is loaded.

It is under construction: see [the plan](docs/plans/0001-datakit-on-arrow-rs.md).

## Install

```r
remotes::install_github("jbearak/datakit")
```

## `:=`

```r
library(dplyr)
library(tibble)
library(datakit)
d <- tibble(age = c(25, 41, NA, 37), g = c(1, 1, 2, 2))
d[age > 35, older] := TRUE            # rows 2 and 4; NA age: not selected
d[, n_in_g, by = g] := .N             # bysort g: gen n_in_g = _N
d[age < 30, age] := age + 0.5
d[, older] := NULL                    # drops older
```

`i`, `by` and the value are evaluated among the columns.

**`NA` in `i`.** Take `age = c(34, 36, NA)`. In R, `age > 35` is
`FALSE TRUE NA`. In Stata it is `FALSE TRUE TRUE`, since Stata counts a
missing value as larger than every number. `d[age > 35, x] := 1`
changes only the second row: `:=` treats `NA` in `i` as `FALSE`, as
data.table and `dplyr::filter()` do. Elsewhere in R you would write
`age > 35 & !is.na(age)`; in `:=`, `!is.na(age)` is optional.

**`by` groups as the rest of R does.** `dplyr::group_by()`, `unique()`,
`count()` and `:=`'s `by` all put `NA` and every tagged NA in one group.
Stata's `bysort` keeps each of `.`, `.a` to `.z` apart; to do the same,
group by `missing_rank()` as well:

```r
d <- tibble(x = c(1, NA, tagged_na("a"), tagged_na("a")))
d[, n, by = x] := .N                          # 1 3 3 3
d[, n, by = .(x, missing_rank(x))] := .N      # 1 1 2 2
d |> count(x, missing_rank(x))                # three groups
```

The same goes for any R function that compares values, such as
`unique()` and `duplicated()`: compare `x` together with
`missing_rank(x)` to tell tagged NAs apart, as in
`distinct(d, x, missing_rank(x))` or
`duplicated(data.frame(x, missing_rank(x)))`.

rlang and data.table also export a `:=`; attach datakit after them.
(dplyr does not export one.)

## Labelled columns

`with_labels()` makes a labelled column. `tagged_na()` makes tagged
NAs, and `na_tag()`, `is_tagged_na()` and `is_plain_na()` read them.
The bits are the same as haven's.

```r
x <- with_labels(c(1, 0, 98), c(No = 0, Yes = 1, DK = tagged_na("d")),
                 label = "Wants a baby")
x[x == 98] <- tagged_na("d")          # 98 becomes DK, a tagged NA
if_else(x == 0, "Yes", x)             # a label assigns its code
```

Its class is `c("datakit_labelled", "haven_labelled", "vctrs_vctr",
type)`. R tries datakit's rules first, so integer codes become doubles
when they must hold a tagged NA or a fraction, with `[<-`, `if_else()`,
`case_when()` and `c()`, and columns whose labels differ combine, haven
loaded or not. haven's functions (`as_factor()`, `zap_labels()`,
`print_labels()`) find `haven_labelled` and work on it. A column haven
read combines with one of datakit's in either order. With haven attached
too, its `tagged_na()`, `na_tag()` and `is_tagged_na()` and datakit's
mask each other; both give the same results.

`:=` treats any column with a `labels` attribute as labelled
(datakit's class, haven's, or another package's): it keeps the class,
changes the codes, and merges value labels, also across the groups of
`by`.

## Coming next

Following the plan: `read_parquet()` and `read_parquet_info()` on
arrow-rs, then `save_parquet()`, then benchmarks and the Parquet docs.
