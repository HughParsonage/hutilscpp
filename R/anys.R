#' Is any or every element of a comparison true?
#'
#' @description Equivalent to \code{any(x <op> y)} and \code{all(x <op> y)}
#' but without allocating the logical vector \code{x <op> y}, and stopping
#' as soon as the answer is known.
#'
#' @param expr An expression of the form \code{x <op> y}, where \code{<op>}
#' is one of \code{==}, \code{!=}, \code{>=}, \code{<=}, \code{>}, \code{<},
#' \code{\%in\%}, \code{\%notin\%}, or \code{\%between\%}.
#' Any other expression is evaluated and passed to \code{any} or \code{all}.
#' @param na.rm \describe{
#' \item{\code{logical(1)}, default: \code{FALSE}}{As in \code{\link[base]{any}}:
#' should comparisons involving missing values be ignored?}
#' }
#' @param .env The environment in which \code{expr} is evaluated.
#' @param nThread \describe{
#' \item{\code{integer(1)}}{Maximum number of threads to use. Threads are
#' only started for vectors of at least 262,144 elements, and only once
#' a serial scan of the first 65,536 elements has not settled the answer.}
#' }
#'
#' @return \code{TRUE}, \code{FALSE}, or \code{NA}: always identical to
#' \code{any(expr, na.rm = na.rm)} or \code{all(expr, na.rm = na.rm)},
#' including when \code{expr} involves missing values.
#'
#' @details
#' The answer is computed in C when \code{x} and \code{y} are logical,
#' integer, or double vectors without a class attribute and:
#'
#' * for the comparison operators, they have the same length or one of
#'   them has length one;
#' * for \code{x \%in\% y} and \code{x \%notin\% y}, always (the
#'   operators being \code{base}'s, or \code{data.table}'s
#'   \code{\%notin\%});
#' * for \code{x \%between\% y}, \code{y} is a numeric vector of length
#'   two and \code{\%between\%} is \code{data.table}'s: so
#'   \code{lower <= x <= upper}, with a missing bound meaning no bound.
#'
#' Otherwise the operands, each evaluated once, are compared by base R:
#' for example character, factor, \code{Date}, or \code{integer64}
#' vectors, operands of unequal lengths that need recycling, or
#' \code{x \%between\% list(lower, upper)} with vector bounds. If an
#' operator has been redefined, for example by another package, the whole
#' expression is evaluated by R as written.
#'
#' Comparisons and \code{\%between\%} read \code{x} in blocks of 1024
#' elements. Each block is compared branch-free, so the compiler can
#' vectorize it, and the scan stops at the first block that settles the
#' answer: one containing a \code{TRUE} for \code{anys}, or a
#' \code{FALSE} for \code{alls}. In the worst case, when the answer is not
#' settled until the end, \code{x} is read once, and no memory is
#' allocated.
#'
#' For \code{\%in\%}, the distinct values of one side are put in a lookup
#' table (indexed directly when they are integers in a compact range,
#' otherwise hashed) and the other side is scanned:
#'
#' * \code{anys(x \%in\% y)} stops at the first value common to both,
#'   with the table built from the shorter side;
#' * \code{alls(x \%in\% y)} with \code{y} no longer than \code{x}
#'   stops at the first \code{x} not in \code{y};
#' * \code{alls(x \%in\% y)} with \code{x} shorter, such as checking
#'   that every year occurs in a long column, scans \code{y} only until
#'   every value of \code{x} has been seen.
#'
#' When the values in the table are a run of consecutive integers, or a
#' single number, membership is tested as a range or an equality, at the
#' speed of a comparison.
#'
#' Each call costs a few microseconds to parse \code{expr}, so base R is
#' faster for vectors of fewer than about 2000 elements.
#'
#' @examples
#' x <- c(1, 5, NA, 2)
#' anys(x > 4)
#' anys(x > 6)                # NA, as any(x > 6)
#' anys(x > 6, na.rm = TRUE)
#' alls(x >= 1, na.rm = TRUE)
#'
#' year <- rep_len(2000:2025, 1e6)
#' alls(2000:2025 %in% year)  # every year present: settled in the first rows
#' alls(year %in% 2000:2025)
#' anys(year %in% c(1999L, 2026L))
#' anys(year == 2010.5)
#'
#' @export
anys <- function(expr,
                 na.rm = FALSE,
                 .env = parent.frame(),
                 nThread = getOption("hutilscpp.nThread", 1L)) {
  sexpr <- substitute(expr)
  ans <- .Call(Canys, sexpr, .env, FALSE, na.rm, check_omp(nThread))
  if (is.logical(ans)) {
    return(ans)
  }
  any_all_base(base::any, sexpr, ans, na.rm, .env)
}

#' @rdname anys
#' @export
alls <- function(expr,
                 na.rm = FALSE,
                 .env = parent.frame(),
                 nThread = getOption("hutilscpp.nThread", 1L)) {
  sexpr <- substitute(expr)
  ans <- .Call(Canys, sexpr, .env, TRUE, na.rm, check_omp(nThread))
  if (is.logical(ans)) {
    return(ans)
  }
  any_all_base(base::all, sexpr, ans, na.rm, .env)
}

# For what Canys leaves to base R. xy is NULL when sexpr is not a comparison
# (nothing has been evaluated yet), otherwise the two evaluated operands,
# which are compared here so that neither is evaluated twice.
any_all_base <- function(base_fn, sexpr, xy, na.rm, .env) {
  if (is.null(xy)) {
    return(base_fn(eval(sexpr, .env, baseenv()), na.rm = na.rm))
  }
  FUN <- eval(sexpr[[1L]], .env, baseenv())
  base_fn(FUN(xy[[1L]], xy[[2L]]), na.rm = na.rm)
}
