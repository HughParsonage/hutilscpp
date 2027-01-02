#' Integer set membership and row checks
#'
#' Test set relations, locate or count rows, or check which required keys occur.
#'
#' @param x,y Plain integer vectors. Names are ignored. In place of a vector,
#'   `y` may be a descriptor from `setrange()`.
#' @param group A plain integer vector of the same length as `x`.
#' @param k A single whole number from zero through `.Machine$integer.max`.
#' @param from,to Finite, whole-number endpoints from `-.Machine$integer.max`
#'   through `.Machine$integer.max`.
#'
#' @details
#' `setsubset(x, y)` checks that every key in `x` occurs in `y`.
#' `setcovers(x, y)` checks that every key in `y` occurs in `x`, allowing
#' extra keys in `x`. `setoverlaps()` checks for a shared key and
#' `setdisjoint()` checks for no shared keys. `setequal_int()` checks for
#' the same distinct keys in both vectors. An empty set is a subset of every
#' set and is disjoint from every set.
#'
#' Set relations ignore duplicates. Row counts include them. `NA_integer_`
#' matches itself. The two index validators treat it as invalid.
#' The vector arguments reject factors, arrays, other classed inputs and
#' implicit conversions from double or logical vectors.
#'
#' `setcovers_by()` and `setequal_by()` apply the corresponding relation to
#' the rows of each observed group against the same `y`. Groups may be
#' interleaved and missing group values form one group.
#'
#' `setrange()` describes all integers from `from` through `to` in constant
#' space, in either direction. Equal endpoints describe one key. Use
#' `integer()` for an empty set. Ordinary two-element vectors describe two
#' keys. Descriptors are accepted only as `y` in this family of functions.
#'
#' @return
#' * The set relations and `is_permutation()` return one logical value.
#'   `is_permutation(x)` checks for exactly a permutation of
#'   `seq_along(x)`, returning true for empty input and false for lengths
#'   above `.Machine$integer.max`.
#' * The grouped relations return an unnamed logical vector in the order of
#'   `unique(group)`.
#' * `first_in()` and `first_not_in()` return the first matching or
#'   nonmatching one-based row position in `x`, or zero if there is none.
#'   `first_duplicate_or_invalid()` returns the first position whose value
#'   repeats or is outside `1..k`, including missing values, or zero if all
#'   values in `x` are valid and unique. Keys absent from `x` are allowed.
#' * `count_in()` and `count_not_in()` return the number of matching or
#'   nonmatching rows in `x`.
#' * `setmissing()` returns the distinct keys in `y` absent from `x` in
#'   first occurrence order in `y`.
#' * `setcheck()` returns a list with `n_outside`, `first_outside` and
#'   `missing`, computed in one scan of `x`.
#' * `setcounts()` returns a list with `counts` in first occurrence order in
#'   `y`, including zeros, and `n_outside`.
#' * `setrange()` returns an inclusive range descriptor.
#'
#' Counts and positions are integers when representable and doubles otherwise.
#' The `counts` vector uses one type for all keys. Missing keys and per-key
#' counts for a range follow its supplied direction.
#'
#' @examples
#' x <- c(20L, 99L, 10L, 20L, 99L)
#' y <- c(20L, 30L, 20L, 10L)
#' setcounts(x, y)
#' setcheck(x, y)
#' setmissing(c(2L, 4L), setrange(5, 1))
#' setcovers_by(1:4, c(1L, 2L, 1L, 2L), c(1L, 3L))
#' @seealso [anys()], [alls()]
#' @export
setsubset <- function(x, y) {
  .Call(Csetsubset, x, y)
}

#' @rdname setsubset
#' @export
setcovers <- function(x, y) {
  .Call(Csetcovers, x, y)
}

#' @rdname setsubset
#' @export
setoverlaps <- function(x, y) {
  .Call(Csetoverlaps, x, y)
}

#' @rdname setsubset
#' @export
setdisjoint <- function(x, y) {
  .Call(Csetdisjoint, x, y)
}

#' @rdname setsubset
#' @export
setequal_int <- function(x, y) {
  .Call(Csetequal_int, x, y)
}

#' @rdname setsubset
#' @export
first_in <- function(x, y) {
  .Call(Csetrows, x, y, FALSE, TRUE)
}

#' @rdname setsubset
#' @export
first_not_in <- function(x, y) {
  .Call(Csetrows, x, y, FALSE, FALSE)
}

#' @rdname setsubset
#' @export
count_in <- function(x, y) {
  .Call(Csetrows, x, y, TRUE, TRUE)
}

#' @rdname setsubset
#' @export
count_not_in <- function(x, y) {
  .Call(Csetrows, x, y, TRUE, FALSE)
}

#' @rdname setsubset
#' @export
setmissing <- function(x, y) {
  .Call(Csetcheck, x, y, FALSE)
}

#' @rdname setsubset
#' @export
setcheck <- function(x, y) {
  .Call(Csetcheck, x, y, TRUE)
}

#' @rdname setsubset
#' @export
setcounts <- function(x, y) {
  .Call(Csetcounts, x, y)
}

#' @rdname setsubset
#' @export
is_permutation <- function(x) {
  .Call(Cis_permutation, x)
}

#' @rdname setsubset
#' @export
first_duplicate_or_invalid <- function(x, k) {
  .Call(Cfirst_duplicate_or_invalid, x, k)
}

#' @rdname setsubset
#' @export
setcovers_by <- function(x, group, y) {
  .Call(Cset_by, x, group, y, FALSE)
}

#' @rdname setsubset
#' @export
setequal_by <- function(x, group, y) {
  .Call(Cset_by, x, group, y, TRUE)
}

#' @rdname setsubset
#' @export
setrange <- function(from, to) {
  .Call(Csetrange, from, to)
}
