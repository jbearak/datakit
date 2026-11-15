#' Make tagged NAs
#'
#' A tagged NA is R's `NA` with a letter, `"a"` to `"z"`, stored in its
#' bits. R sees an ordinary `NA`: `is.na()` is `TRUE`, comparisons give
#' `NA`, and a function that knows nothing of tags treats it as missing.
#' datakit's functions read the letter, so data can record why a value
#' is missing (refused, don't know, not asked) and keep the reasons
#' apart. They correspond to Stata's extended missing values `.a` to
#' `.z`; in R you write them as `tagged_na("a")` to `tagged_na("z")`.
#'
#' Only a double vector can hold a tagged NA. Integer, logical and
#' factor vectors cannot, so `:=` and `[<-` on a labelled column turn
#' integer codes into doubles when they are given one.
#'
#' The bits are haven's, so a tagged NA made by datakit is one to haven
#' and the other way round. With haven attached as well, haven's
#' `tagged_na()` and datakit's mask each other; the differences are that
#' datakit's keeps names (so `tagged_na(c(Refused = "r"))` can be a
#' labels entry), and takes only `"a"` to `"z"`, where haven's takes any
#' character, since `"ab"`, `"A"` or `NA` is more likely a typo.
#'
#' @param ... Letters `"a"` to `"z"`, as character vectors; combined with
#'   `c()`, keeping names.
#' @return A double vector as long as the letters, each element `NA`
#'   with its letter, with the letters' names.
#' @seealso [na_tag()] gives the letters back; [is_tagged_na()] and
#'   [is_plain_na()] say which values are which.
#' @examples
#' x <- c(1, tagged_na("d"), NA)
#' x                                   # 1 NA NA
#' is.na(x)                            # FALSE TRUE TRUE
#' na_tag(x)                           # NA "d" NA
#' tagged_na("a", "b")                 # NA NA, with letters a and b
#' tagged_na(c(Refused = "r"))         # a named one, for labels:
#' c(No = 0, Yes = 1, Refused = tagged_na("r"))
#' @export
tagged_na <- function(...) {
  x <- c(...)
  if (is.null(x)) x <- character()
  if (!is.character(x)) stop("tagged_na() takes letters \"a\" to \"z\", not ", class(x)[1], call. = FALSE)
  bad <- !(x %in% letters)
  if (any(bad)) {
    stop("tagged_na() takes lowercase letters \"a\" to \"z\", not ", encodeString(x[bad][1], quote = "\""), call. = FALSE)
  }
  # NA_real_'s eight bytes, little-endian, once per element; the letter
  # goes in byte 5, which is bits 32 to 39.
  bytes <- rep(as.raw(c(0xa2, 0x07, 0, 0, 0, 0, 0xf0, 0x7f)), length(x))
  bytes[seq(5, by = 8, length.out = length(x))] <- charToRaw(paste(x, collapse = ""))
  out <- readBin(bytes, "double", n = length(x), size = 8, endian = "little")
  names(out) <- names(x)
  out
}

#' The letter of each tagged NA
#'
#' `na_tag(x)` reads each value's letter: `"a"` to `"z"` for a tagged NA
#' ([tagged_na()]), and `NA` for a number or an untagged `NA` or `NaN`.
#' It only reads; `x` is not changed.
#'
#' `x` may also be an integer, logical or factor vector. None of these
#' can hold a tagged NA (a factor's codes are integers), so the result
#' is all `NA`. Accepting them lets code ask about any column without
#' checking its type first.
#'
#' haven has a `na_tag()` too, which gives the same letters. It differs
#' in two ways: it is an error for anything but a double, and it drops
#' names, where this one keeps them.
#'
#' @param x A double, integer, logical or factor vector, labelled or
#'   not; a `Date` or `POSIXct` too, as they are doubles.
#' @return A character vector as long as `x`, with its names.
#' @examples
#' x <- c(1, tagged_na("d"), NA, NaN)
#' na_tag(x)                       # NA "d" NA NA
#' na_tag(c(a = 1L, b = NA))       # a = NA, b = NA: integers hold no tag
#' @export
na_tag <- function(x) {
  if (is.double(x)) {
    out <- .Call(C_na_tag, x)
  } else if (is.integer(x) || is.logical(x) || is.factor(x)) {
    out <- rep(NA_character_, length(x))
  } else {
    stop("x must be a double, integer, logical or factor vector, not ", class(x)[1], call. = FALSE)
  }
  names(out) <- names(x)
  out
}

#' Which values are tagged NAs, and which plain NAs
#'
#' R's `is.na()` is `TRUE` for every missing value. These tell the two
#' kinds apart:
#'
#' - `is_tagged_na(x)` is `TRUE` where `x` is a tagged NA
#'   ([tagged_na()]); `is_tagged_na(x, tag)` only where its letter is
#'   one of `tag`.
#' - `is_plain_na(x)` is `TRUE` where `x` is missing with no letter:
#'   `NA`, and `NaN`, which has no letter either.
#'
#' For every value, `is.na(x)` is `is_tagged_na(x) | is_plain_na(x)`.
#'
#' haven's `is_tagged_na()` takes one `tag`; this one takes several.
#'
#' @inheritParams na_tag
#' @param tag `NULL` for any letter, or letters `"a"` to `"z"`.
#' @return A logical vector as long as `x`, without names.
#' @examples
#' x <- c(1, tagged_na("d"), tagged_na("r"), NA)
#' is.na(x)                        # FALSE TRUE TRUE TRUE
#' is_tagged_na(x)                 # FALSE TRUE TRUE FALSE
#' is_tagged_na(x, "d")            # FALSE TRUE FALSE FALSE
#' is_tagged_na(x, c("d", "r"))    # FALSE TRUE TRUE FALSE
#' is_plain_na(x)                  # FALSE FALSE FALSE TRUE
#' @export
is_tagged_na <- function(x, tag = NULL) {
  tags <- na_tag(x)
  if (is.null(tag)) return(unname(!is.na(tags)))
  if (!is.character(tag) || !length(tag) || anyNA(tag) || !all(tag %in% letters)) {
    stop("tag must be letters \"a\" to \"z\"", call. = FALSE)
  }
  unname(tags %in% tag)
}

#' @rdname is_tagged_na
#' @export
is_plain_na <- function(x) unname(is.na(x) & is.na(na_tag(x)))

#' Each value's place among the missing values
#'
#' `missing_rank(x)` gives `0` for a number, `1` for `NA` or `NaN`, and
#' `2` to `27` for the tagged NAs `"a"` to `"z"` ([tagged_na()]). It is
#' a key to group or sort by beside `x`, so that the tagged NAs stay
#' apart, as Stata's `bysort` and `sort` keep `.a` to `.z` apart, and
#' come in Stata's order: numbers, then `NA`, then `"a"` to `"z"`.
#'
#' R's grouping (`dplyr::group_by()`, `unique()`, `count()`, `:=`'s `by`)
#' puts `NA` and every tagged NA in one group. Grouping by
#' `missing_rank(x)` as well keeps them apart.
#'
#' @param x A double, integer or logical vector, labelled or not, a
#'   `Date` or a `POSIXct`. Integers and logicals hold no tagged NA, so
#'   theirs are `0` and `1` only.
#' @return An integer vector as long as `x`, with no names or class.
#' @examples
#' x <- c(2, NA, tagged_na("b"), 1, tagged_na("a"))
#' missing_rank(x)                       # 0 1 3 0 2
#' y <- x[order(missing_rank(x), x)]     # 1 2 NA NA NA
#' na_tag(y)                             # NA NA NA "a" "b": Stata's order
#'
#' d <- data.frame(x = x)
#' d[, n, by = .(x, missing_rank(x))] := .N
#' d$n                                   # 1 1 1 1 1: each missing apart
#' @export
missing_rank <- function(x) {
  if (is.factor(x) || !(is.double(x) || is.integer(x) || is.logical(x))) {
    stop("x must be a double, integer, logical, Date, POSIXct or labelled vector, not ", class(x)[1], call. = FALSE)
  }
  .Call(C_missing_rank, x)
}
