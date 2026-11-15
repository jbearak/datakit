#' Labelled columns
#'
#' A labelled column holds codes, numbers that stand for answers, with
#' their value labels, the text of each code: `1` is `"Yes"`, `0` is
#' `"No"`. It is a `datakit_labelled`: an integer or double vector of
#' codes, which may hold tagged NAs ([tagged_na()]), with the value
#' labels in its `labels` attribute and the variable label (one string
#' describing the column) in `label`. Its class is
#' `c("datakit_labelled", "haven_labelled", "vctrs_vctr", type)`, made
#' without haven, so haven need not be installed or loaded. R tries
#' datakit's rules first, so they hold whether haven is loaded or not;
#' haven's functions, such as `haven::as_factor()`, `zap_labels()` and
#' `print_labels()`, find `haven_labelled` further down and work on it.
#' `with_labels()` makes one.
#'
#' **Missing values.** Every missing value, `NA` and tagged NAs alike,
#' is `NA` to `is.na()`, comparisons and arithmetic, as R's rules say.
#' [na_tag()] gives the letters. `unique()`, `count()` and `group_by()`
#' put every missing value in one group, as for any double; group by
#' [missing_rank()] as well to keep the tagged NAs apart.
#'
#' **Text and factors.** `as.character(x)` gives, for each value that is
#' not missing, its label, or its number where it has none, and `NA` for
#' every missing value. `factor(x)` and `table(x)` follow from it: levels
#' are the values present, in code order, by their text, and no missing
#' value is a level. Printing shows code and label, `1 [Yes]`, and
#' `NA(r) [Refused]` for `tagged_na("r")` labelled `"Refused"`.
#'
#' **Comparisons and arithmetic.** `x == 1`, `x > 0`, `x %in% c(1, 5)`
#' and `match(1, x)` compare codes. A label stands for its code in `==`
#' and `!=`: `x == "Yes"` is `x == 1`. A label of a tagged NA is an
#' error there, since `NA` compares as `NA` (write `is_tagged_na(x,
#' "r")`). `<`, `>`, `<=` and `>=` with text are errors for now.
#' `x %in% c("Yes", "No")` compares codes with text and is `FALSE`
#' throughout; write the codes. Arithmetic, math and summaries (`x + 1`,
#' `abs(x)`, `sum(x)`, `mean(x)`, `max(x)`, `median(x)`, `quantile(x)`)
#' give plain numbers: a computed number has no label.
#'
#' **Combining.** Two labelled columns combine to one with the union of
#' their labels, and so does a `datakit_labelled` with a `haven_labelled`
#' (one haven read, say), in either order; the result is a
#' `datakit_labelled`. A code, or a tagged NA, with different text in the
#' two is an error; relabel first with `with_labels()`. The variable
#' label and display format are the first ones found. A labelled column
#' and plain numbers combine to a labelled column with the labelled
#' side's labels, so `if_else(cond, x, 99)` keeps them. Those labels
#' still describe the old codes: `case_when(x == 1 ~ 2, .default = x)`
#' leaves code 2 with code 2's old label. Base `ifelse()` drops the class
#' and labels; use `dplyr::if_else()`.
#'
#' **Integer codes.** Codes stay integers until they are given a value
#' an integer cannot hold, a tagged NA or a fraction; then they become
#' doubles. So `x[x == 98] <- tagged_na("d")`, `if_else(x == 98,
#' tagged_na("d"), x)` and `case_when(x == 98 ~ tagged_na("d"), .default
#' = x)` all work on integer codes, with haven loaded or not.
#'
#' **Plain vectors.** `as.numeric(x)` and `vctrs::vec_data(x)` give the
#' codes with no attributes, tagged NAs kept; `unclass(x)` keeps
#' `labels` and `label`. `as.integer(x)` is an error when `x` holds
#' tagged NAs or fractions. A label assigns its code, as in `x[i] <-
#' "No"`, `if_else(cond, "No", x)` or `d[i, x] := "Refused"`; a string
#' that labels no code, or two, is an error.
#'
#' @param x The codes: an integer or double vector, or a labelled column
#'   (`datakit_labelled`, `haven_labelled`, or another class with a
#'   `labels` attribute), whose codes are kept and whose labels are
#'   replaced.
#' @param labels The value labels: the codes, each named by its text, as
#'   in `c(No = 0, Yes = 1)`. Codes are numbers or tagged NAs (`Refused =
#'   tagged_na("r")`), each at most once; a plain `NA` or `NaN` cannot
#'   be labelled, and every text must be a non-empty string.
#' @param label The variable label: one string saying what the column
#'   is, as in `"Wants a baby"`. `NULL` keeps `x`'s.
#'   The argument names follow `haven::labelled(x, labels, label)`, and
#'   are the names of the attributes the column keeps them in.
#' @return A `datakit_labelled` with `x`'s codes, of `x`'s type. Its
#'   labels are kept as doubles in code order, tagged NAs last.
#' @examples
#' # Double codes, the usual kind:
#' x <- with_labels(c(1, 0, NA, 1),
#'                  c(No = 0, Yes = 1, Refused = tagged_na("r")),
#'                  label = "Wants a baby")
#' x                   # 1 [Yes] 0 [No] NA 1 [Yes]
#' x == "Yes"          # TRUE FALSE NA TRUE
#' x[3] <- "Refused"   # the third value becomes tagged_na("r")
#' na_tag(x)           # NA NA "r" NA
#' as.character(x)     # "Yes" "No" NA "Yes"
#'
#' # Integer codes (note the L): the labels can still name a tagged NA,
#' # and the codes become doubles when they are given one.
#' y <- with_labels(c(1L, 0L, 1L), c(No = 0, Yes = 1, Refused = tagged_na("r")))
#' typeof(y)           # "integer"
#' y[2] <- "Refused"
#' typeof(y)           # "double"
#'
#' # Combining two columns gives the union of their labels.
#' z <- with_labels(c(0, tagged_na("d")), c(No = 0, "Don't know" = tagged_na("d")))
#' names(attr(c(x, z), "labels"))   # "No" "Yes" "Don't know" "Refused"
#' @name datakit_labelled
#' @aliases with_labels
#' @export
with_labels <- function(x, labels, label = NULL) {
  if (is.null(label)) label <- attr(x, "label", exact = TRUE)
  format <- attr(x, "format", exact = TRUE)
  if (is_labelled(x)) x <- vctrs::vec_data(x)
  # x is now bare codes: an integer or double vector with no class. A
  # factor or a Date (which have a class) is refused.
  is_codes <- (is.double(x) || is.integer(x)) && !is.object(x)
  if (!is_codes) {
    stop("x must be an integer or double vector, not ", class(x)[1], call. = FALSE)
  }
  if (!is.null(label) && !(is.character(label) && length(label) == 1 && !is.na(label))) {
    stop("label must be a string or NULL", call. = FALSE)
  }
  new_labelled(x, checked_labels(labels), label, format)
}

# The classes whose columns `:=` and the combining rules read through
# their `labels` attribute.
LABELLED <- c("datakit_labelled", "haven_labelled")

# Whether x is a labelled column: integer or double codes of one of the
# labelled classes (whose `labels` may be missing, as no labels), or of
# another class with a `labels` attribute, except classes whose values
# carry a unit or a meaning of their own (dates, times, durations,
# factors, 64-bit integers, units), which keep their own rules.
is_labelled <- function(x) {
  (is.double(x) || is.integer(x)) &&
    (inherits(x, LABELLED) ||
       (!is.null(attr(x, "labels", exact = TRUE)) && !inherits(x, VALUE_CLASSES)))
}

VALUE_CLASSES <- c("factor", "Date", "POSIXt", "difftime", "integer64", "units", "hms")

#' Check value labels given to with_labels()
#'
#' Called by [with_labels()] on its `labels` argument, before the column
#' is made. It returns the labels as doubles with their names, or stops
#' with an error saying what is wrong: labels that are not numbers, a
#' code with no text, a plain `NA` or `NaN` as a code (only numbers and
#' tagged NAs can be labelled), or a code given twice.
#'
#' @param labels The `labels` given to `with_labels()`.
#' @return `labels` as a named double vector, in the order given.
#' @examples
#' checked_labels(c(No = 0L, Yes = 1L))         # No = 0, Yes = 1, as doubles
#' checked_labels(c(No = 0, No2 = 0))           # error: code 0 more than once
#' checked_labels(c(Missing = NA))              # error: cannot label NA
#' @noRd
checked_labels <- function(labels) {
  if (!(is.double(labels) || is.integer(labels)) || is.object(labels)) {
    stop("labels must be an integer or double vector, not ", class(labels)[1], call. = FALSE)
  }
  labels <- stats::setNames(as.double(labels), names(labels))
  text <- names(labels)
  if (length(labels) && (is.null(text) || anyNA(text) || any(!nzchar(text)))) {
    stop("labels must each have a name, its text", call. = FALSE)
  }
  if (any(is.na(labels) & is.na(na_tag(labels)))) stop("labels cannot label NA or NaN, only numbers and tagged NAs", call. = FALSE)
  keys <- label_keys(labels)
  if (anyDuplicated(keys)) stop("labels has code ", keys[anyDuplicated(keys)], " more than once", call. = FALSE)
  labels
}

# The class around the codes `x`, with `labels` in code order and the
# display format, if any.
new_labelled <- function(x, labels, label, format = NULL) {
  attributes(x) <- NULL
  vctrs::new_vctr(x, labels = in_code_order(labels), label = label, format = format,
                  class = c("datakit_labelled", "haven_labelled"), inherit_base_type = TRUE)
}

#' Sort value labels into code order
#'
#' Called by `new_labelled()`, so that every labelled column keeps its
#' labels in one order, whoever made it: numbers from smallest to
#' largest, then tagged NAs from `"a"` to `"z"`, the order
#' [missing_rank()] gives. `NULL` gives no labels.
#'
#' @param labels Value labels, a named numeric vector, or `NULL`.
#' @return The labels as a named double vector, in code order.
#' @examples
#' in_code_order(c(Yes = 1, Refused = tagged_na("r"), No = 0, DK = tagged_na("d")))
#' # No = 0, Yes = 1, DK = NA(d), Refused = NA(r)
#' @noRd
in_code_order <- function(labels) {
  if (is.null(labels)) return(stats::setNames(double(), character()))
  labels <- stats::setNames(as.double(labels), names(labels))
  labels[order(missing_rank(labels), labels)]
}

# Each code as text, ".r" for a tagged NA, to match codes by: match()
# pairs every NA with every other.
label_keys <- function(codes) {
  codes <- as.double(codes)
  tags <- na_tag(codes)
  unname(ifelse(is.na(tags), sprintf("%.17g", codes), paste0(".", tags)))
}

labels_of <- function(x) attr(x, "labels", exact = TRUE)
label_of <- function(x) attr(x, "label", exact = TRUE)
format_of <- function(x) attr(x, "format", exact = TRUE)

# The labels `a` and `b` together, `a` as it is when `b` adds nothing,
# else in code order. A code with two texts is an error.
union_labels <- function(a, b) {
  all <- c(stats::setNames(as.double(a), names(a)), stats::setNames(as.double(b), names(b)))
  keys <- label_keys(all)
  first <- !duplicated(keys)
  kept <- all[first]
  text <- names(kept)[match(keys, keys[first])]
  clash <- which(names(all) != text)
  if (length(clash)) {
    i <- clash[[1]]
    stop("Can't combine labels: code ", keys[[i]], " is \"", text[[i]], "\" in one and \"", names(all)[[i]],
         "\" in the other; relabel one with with_labels()", call. = FALSE)
  }
  if (length(kept) == length(a) && !is.null(a)) return(a)
  in_code_order(kept)
}

# The plain codes of a labelled value, other values as they are.
plain <- function(x) if (is_labelled(x)) vctrs::vec_data(x) else x

# `codes` with x's attributes: its class, labels and the rest. Codes
# that became doubles get a class that says so, and double labels.
recoded <- function(x, codes, labels = labels_of(x)) {
  attrs <- attributes(x)
  attrs$names <- names(codes)
  if (is.double(codes) && !is.null(attrs$class)) attrs$class[attrs$class == "integer"] <- "double"
  if (is.double(codes) && is.integer(labels)) labels <- stats::setNames(as.double(labels), names(labels))
  attrs$labels <- labels
  attributes(codes) <- attrs[!vapply(attrs, is.null, NA)]
  codes
}

#' The label of each value
#'
#' The text that `x`'s value labels give each of `values`, or `NA` where
#' a value has none. Numbers match by value and tagged NAs by letter; a
#' plain `NA` has no label. It is what printing (`format()`) and
#' `as.character()` show.
#'
#' @param x A labelled column, whose `labels` are used.
#' @param values The values to look up; `x`'s own by default.
#' @return A character vector as long as `values`.
#' @examples
#' x <- with_labels(c(1, 0, tagged_na("r"), NA, 7),
#'                  c(No = 0, Yes = 1, Refused = tagged_na("r")))
#' val_label(x)                 # "Yes" "No" "Refused" NA NA
#' val_label(x, c(0, 0))        # "No" "No"
#' @noRd
val_label <- function(x, values = x) {
  labels <- labels_of(x)
  values <- as.double(plain(values))
  out <- rep(NA_character_, length(values))
  if (is.null(labels)) return(out)
  codes <- as.double(labels)
  text <- names(labels)
  # match() pairs NA with NA, so NA keys stay out of both sides.
  number <- !is.na(values)
  coded <- !is.na(codes)
  out[number] <- text[coded][match(values[number], codes[coded])]
  tags <- na_tag(values)
  code_tags <- na_tag(codes)
  out[!is.na(tags)] <- text[!is.na(code_tags)][match(tags[!is.na(tags)], code_tags[!is.na(code_tags)])]
  out
}

#' The code each label stands for
#'
#' Turns text into codes wherever a label is given in place of a code:
#' `x == "Yes"`, `x[i] <- "No"`, `if_else(cond, "No", x)` and `d[i, x]
#' := "Refused"`. A string that labels no code, or labels two, is an
#' error, since it names no one code. `NA` gives `NA`.
#'
#' @param text A character vector of labels.
#' @param labels Value labels, a named numeric vector.
#' @return A double vector of codes as long as `text`.
#' @examples
#' labels <- c(No = 0, Yes = 1, Refused = tagged_na("r"))
#' text_codes(c("Yes", NA, "Refused"), labels)   # 1 NA NA(r)
#' text_codes("Maybe", labels)                   # error: not a label
#' @noRd
text_codes <- function(text, labels) {
  text_of <- names(labels) %||% character()
  hit <- match(text, text_of)
  unknown <- !is.na(text) & is.na(hit)
  if (any(unknown)) {
    shown <- if (length(text_of)) paste0("\"", text_of, "\"", collapse = ", ") else "none"
    stop("\"", text[unknown][[1]], "\" is not a label of this column; its labels are ", shown, call. = FALSE)
  }
  shared <- !is.na(text) & text %in% text_of[duplicated(text_of)]
  if (any(shared)) stop("\"", text[shared][[1]], "\" labels more than one code; give the code", call. = FALSE)
  unname(as.double(labels))[hit]
}

# Whether the doubles `v` are whole numbers an integer holds, with no
# NaN or tagged NA, which only a double keeps.
fits_integer <- function(v) {
  if (!is.double(v)) return(TRUE)
  known <- v[!is.na(v)]
  all(known == trunc(known) & abs(known) <= .Machine$integer.max) && !any(is.nan(v)) &&
    !any(is_tagged_na(v[is.na(v)]))
}

#' Convert codes to another labelled column's type
#'
#' Part of vctrs' casting for labelled columns: called by
#' `labelled_cast()` and the `vec_cast()` methods when values are put
#' into a labelled column of type `to`. If `to`'s codes are doubles, the
#' result is doubles. If they are integers, the result is integers, and
#' a fraction or a tagged NA, which an integer cannot hold, is an error
#' (vctrs' "lossy cast") rather than being lost.
#'
#' @param x The values: codes, labelled or not.
#' @param to The labelled column they go into.
#' @param x_arg,to_arg,call Passed on to vctrs for its error messages.
#' @return `x`'s codes as a plain integer or double vector.
#' @examples
#' to <- with_labels(1L, c(Yes = 1))
#' codes_as(c(1, 0), to, "x", "to", NULL)        # 1L 0L
#' codes_as(tagged_na("a"), to, "x", "to", NULL) # error: lossy cast
#' @noRd
codes_as <- function(x, to, x_arg, to_arg, call) {
  x <- plain(x)
  if (is.double(vctrs::vec_data(to))) return(as.double(x))
  out <- vctrs::vec_cast(x, integer(), x_arg = x_arg, call = call)
  if (is.double(x)) {
    out <- vctrs::maybe_lossy_cast(out, x, to, lossy = is_tagged_na(x), x_arg = x_arg, to_arg = to_arg, call = call)
  }
  out
}

#' The type of two labelled columns combined
#'
#' vctrs combines two columns (in `c()`, `if_else()`, `case_when()`,
#' `bind_rows()`) by first asking for their common type, the
#' "prototype": an empty vector with the class and attributes the result
#' will have. The `vec_ptype2()` methods for two labelled columns call
#' this. The result is a `datakit_labelled` with the union of both
#' columns' labels (a code with two texts is an error), the first
#' variable label and format found, and integer codes only if both
#' columns' codes are integers.
#'
#' @param x,y The two columns.
#' @param x_arg,y_arg,call Passed on to vctrs for its error messages.
#' @return An empty `datakit_labelled`.
#' @examples
#' a <- with_labels(1L, c(No = 0, Yes = 1), label = "A")
#' b <- with_labels(2, c(Maybe = 2))
#' labelled_ptype2(a, b, "a", "b", NULL)
#' # <datakit_labelled<double>[0]>: A, with labels No, Yes, Maybe
#' @noRd
labelled_ptype2 <- function(x, y, x_arg, y_arg, call) {
  if (!is_labelled(x) || !is_labelled(y)) vctrs::stop_incompatible_type(x, y, x_arg = x_arg, y_arg = y_arg, call = call)
  both_integer <- is.integer(vctrs::vec_data(x)) && is.integer(vctrs::vec_data(y))
  new_labelled(if (both_integer) integer() else double(), union_labels(labels_of(x), labels_of(y)),
               label_of(x) %||% label_of(y), format_of(x) %||% format_of(y))
}

#' Convert one labelled column to another's type
#'
#' After `labelled_ptype2()` has chosen the common type, vctrs converts
#' each column to it with `vec_cast()`; the `vec_cast()` methods between
#' labelled columns call this. The result has `to`'s class and
#' attributes and `x`'s codes. If `x` has a label that `to` lacks, the
#' cast would lose it, so that is an error.
#'
#' @param x The column to convert.
#' @param to The labelled column whose type it takes.
#' @param x_arg,to_arg,call Passed on to vctrs for its error messages.
#' @return `x`'s codes with `to`'s class and attributes.
#' @examples
#' to <- with_labels(double(), c(No = 0, Yes = 1))
#' labelled_cast(with_labels(1L, c(Yes = 1)), to, "x", "to", NULL)  # 1 [Yes]
#' labelled_cast(with_labels(2, c(Maybe = 2)), to, "x", "to", NULL) # error
#' @noRd
labelled_cast <- function(x, to, x_arg, to_arg, call) {
  if (!is_labelled(x) || !is_labelled(to)) vctrs::stop_incompatible_cast(x, to, x_arg = x_arg, to_arg = to_arg, call = call)
  extra <- setdiff(label_keys(labels_of(x)), label_keys(labels_of(to)))
  if (length(extra)) {
    vctrs::stop_incompatible_cast(x, to, x_arg = x_arg, to_arg = to_arg, call = call,
                                  details = paste0("Code ", extra[[1]], " has a label that `", to_arg %|% "to",
                                                   "` lacks, so the cast would drop it."))
  }
  recoded(to, codes_as(x, to, x_arg, to_arg, call))
}

`%|%` <- function(x, y) if (nzchar(x)) x else y

#' Whether `x[i] <- value` needs double codes
#'
#' Called by the `[<-` and `[[<-` methods before they assign, so that a
#' labelled column with integer codes becomes doubles first when given a
#' value an integer cannot hold: a tagged NA or a fraction. Text is
#' first turned into the codes it labels.
#'
#' @param x The labelled column being assigned into.
#' @param value The value given.
#' @return `TRUE` or `FALSE`.
#' @examples
#' x <- with_labels(c(1L, 0L), c(No = 0, Yes = 1, Refused = tagged_na("r")))
#' needs_double(x, 1)              # FALSE
#' needs_double(x, 0.5)            # TRUE
#' needs_double(x, "Refused")      # TRUE: it labels tagged_na("r")
#' @noRd
needs_double <- function(x, value) {
  if (is.character(value)) value <- text_codes(value, labels_of(x))
  value <- plain(value)
  is.double(value) && !is.object(value) && !fits_integer(value)
}

#' @export
`[<-.datakit_labelled` <- function(x, ..., value) {
  if (is.integer(vctrs::vec_data(x)) && needs_double(x, value)) x <- recoded(x, as.double(vctrs::vec_data(x)))
  NextMethod()
}

#' @export
`[[<-.datakit_labelled` <- function(x, ..., value) {
  if (is.integer(vctrs::vec_data(x)) && needs_double(x, value)) x <- recoded(x, as.double(vctrs::vec_data(x)))
  NextMethod()
}

#' @export
vec_ptype_abbr.datakit_labelled <- function(x, ...) {
  if (is.integer(vctrs::vec_data(x))) "int+lbl" else "dbl+lbl"
}

#' @export
vec_ptype_full.datakit_labelled <- function(x, ...) {
  paste0("datakit_labelled<", typeof(vctrs::vec_data(x)), ">")
}

# The header and footer, so that printing is the same with haven loaded
# or not: the labels are shown beside each value, not again below. For
#
#   x <- with_labels(c(1, 0, tagged_na("r")),
#                    c(No = 0, Yes = 1, Refused = tagged_na("r")),
#                    label = "Wants a baby")
#
# print(x) shows
#
#   <datakit_labelled<double>[3]>: Wants a baby
#   [1] 1 [Yes]          0 [No]           NA(r) [Refused]
#' @export
obj_print_header.datakit_labelled <- function(x, ...) {
  label <- label_of(x)
  cat("<", vctrs::vec_ptype_full(x), "[", length(x), "]>", if (!is.null(label)) paste0(": ", label), "\n", sep = "")
  invisible(x)
}

#' @export
obj_print_footer.datakit_labelled <- function(x, ...) invisible(x)

#' @export
format.datakit_labelled <- function(x, ...) {
  codes <- vctrs::vec_data(x)
  tags <- na_tag(as.double(codes))
  shown <- ifelse(is.na(codes), ifelse(is.na(tags), "NA", paste0("NA(", tags, ")")), as.character(codes))
  text <- val_label(x)
  ifelse(is.na(text), shown, paste0(shown, " [", text, "]"))
}

#' @export
as.character.datakit_labelled <- function(x, ...) {
  codes <- vctrs::vec_data(x)
  text <- val_label(x)
  out <- ifelse(is.na(text), as.character(codes), text)
  out[is.na(codes)] <- NA_character_
  out
}

#' @export
mtfrm.datakit_labelled <- function(x) vctrs::vec_data(x)

#' @export
vec_ptype2.datakit_labelled.datakit_labelled <- function(x, y, ..., x_arg = "", y_arg = "", call = rlang::caller_env()) {
  labelled_ptype2(x, y, x_arg, y_arg, call)
}
#' @export
vec_ptype2.datakit_labelled.haven_labelled <- vec_ptype2.datakit_labelled.datakit_labelled
#' @export
vec_ptype2.haven_labelled.datakit_labelled <- vec_ptype2.datakit_labelled.datakit_labelled

#' @export
vec_ptype2.datakit_labelled.double <- function(x, y, ...) new_labelled(double(), labels_of(x), label_of(x), format_of(x))
#' @export
vec_ptype2.double.datakit_labelled <- function(x, y, ...) new_labelled(double(), labels_of(y), label_of(y), format_of(y))

#' @export
vec_ptype2.datakit_labelled.integer <- function(x, y, ...) {
  new_labelled(vctrs::vec_ptype(vctrs::vec_data(x)), labels_of(x), label_of(x), format_of(x))
}
#' @export
vec_ptype2.integer.datakit_labelled <- function(x, y, ...) {
  new_labelled(vctrs::vec_ptype(vctrs::vec_data(y)), labels_of(y), label_of(y), format_of(y))
}

# Text is a label, so the codes it gives may be tagged NAs: doubles.
#' @export
vec_ptype2.datakit_labelled.character <- function(x, y, ...) new_labelled(double(), labels_of(x), label_of(x), format_of(x))
#' @export
vec_ptype2.character.datakit_labelled <- function(x, y, ...) new_labelled(double(), labels_of(y), label_of(y), format_of(y))

#' @export
vec_cast.datakit_labelled.datakit_labelled <- function(x, to, ..., x_arg = "", to_arg = "", call = rlang::caller_env()) {
  labelled_cast(x, to, x_arg, to_arg, call)
}
#' @export
vec_cast.datakit_labelled.haven_labelled <- vec_cast.datakit_labelled.datakit_labelled
#' @export
vec_cast.haven_labelled.datakit_labelled <- vec_cast.datakit_labelled.datakit_labelled

#' @export
vec_cast.datakit_labelled.double <- function(x, to, ..., x_arg = "", to_arg = "", call = rlang::caller_env()) {
  recoded(to, codes_as(x, to, x_arg, to_arg, call))
}
#' @export
vec_cast.datakit_labelled.integer <- vec_cast.datakit_labelled.double

#' @export
vec_cast.datakit_labelled.character <- function(x, to, ..., x_arg = "", to_arg = "", call = rlang::caller_env()) {
  recoded(to, codes_as(text_codes(x, labels_of(to)), to, x_arg, to_arg, call))
}

#' @export
vec_cast.double.datakit_labelled <- function(x, to, ...) as.double(vctrs::vec_data(x))

#' @export
vec_cast.integer.datakit_labelled <- function(x, to, ..., x_arg = "", to_arg = "", call = rlang::caller_env()) {
  codes_as(x, integer(), x_arg, to_arg, call)
}

#' @export
#' @method vec_arith datakit_labelled
vec_arith.datakit_labelled <- function(op, x, y, ...) {
  codes <- vctrs::vec_data(x)
  # -x and +x arrive with y as vctrs' MISSING().
  if (inherits(y, "MISSING")) {
    return(switch(op, "-" = -codes, "+" = codes, vctrs::stop_incompatible_op(op, x, y)))
  }
  vctrs::vec_arith_base(op, codes, plain(y))
}

#' @export
#' @method vec_arith.numeric datakit_labelled
vec_arith.numeric.datakit_labelled <- function(op, x, y, ...) vctrs::vec_arith_base(op, x, vctrs::vec_data(y))

#' @export
vec_math.datakit_labelled <- function(.fn, .x, ...) vctrs::vec_math_base(.fn, vctrs::vec_data(.x), ...)

#' @export
Summary.datakit_labelled <- function(..., na.rm = FALSE) {
  do.call(.Generic, c(lapply(list(...), plain), na.rm = na.rm))
}

#' @export
median.datakit_labelled <- function(x, na.rm = FALSE, ...) stats::median(vctrs::vec_data(x), na.rm = na.rm, ...)

#' @export
quantile.datakit_labelled <- function(x, ...) stats::quantile(vctrs::vec_data(x), ...)

#' @export
summary.datakit_labelled <- function(object, ...) summary(vctrs::vec_data(object), ...)

# == and != with a string compare the code it labels. A label of a
# tagged NA would compare as NA on every row, so it is an error. <, >,
# <= and >= with a string are errors for now (issue #10 would compare
# by the codes' order). Everything else goes on to vctrs.
#' @export
Ops.datakit_labelled <- function(e1, e2) {
  if (nargs() == 2 && (is.character(e1) || is.character(e2)) && .Generic %in% c("==", "!=", "<", ">", "<=", ">=")) {
    if (!.Generic %in% c("==", "!=")) {
      stop("`", .Generic, "` with a label is not supported; compare codes, as in x ", .Generic, " 1", call. = FALSE)
    }
    labelled <- if (is.character(e1)) e2 else e1
    text <- if (is.character(e1)) e1 else e2
    codes <- text_codes(text, labels_of(labelled))
    missing <- !is.na(text) & is.na(codes)
    if (any(missing)) {
      tag <- na_tag(codes[missing][[1]])
      stop("\"", text[missing][[1]], "\" labels the missing value .", tag, ", and NA compares as NA; write is_tagged_na(x, \"",
           tag, "\")", call. = FALSE)
    }
    return(get(.Generic)(vctrs::vec_data(labelled), codes))
  }
  NextMethod()
}
