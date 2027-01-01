library(hutilscpp)
library(data.table)

ops <- c("==", "!=", ">=", "<=", ">", "<")

# Compare anys / alls with base any / all for `x <op> y`, both values of
# na.rm, and return the number of mismatches (so a failure names the inputs).
# With in_c = TRUE, also count a mismatch if the C path did not answer.
mismatches <- function(x, y, nThread = 1L, operators = ops, in_c = FALSE) {
  bad <- 0L
  for (op in operators) {
    e <- call(op, quote(x), quote(y))
    for (na.rm in c(FALSE, TRUE)) {
      expected_any <- any(eval(e), na.rm = na.rm)
      expected_all <- all(eval(e), na.rm = na.rm)
      got_any <- eval(substitute(anys(E, na.rm = R, nThread = N), list(E = e, R = na.rm, N = nThread)))
      got_all <- eval(substitute(alls(E, na.rm = R, nThread = N), list(E = e, R = na.rm, N = nThread)))
      if (!isTRUE(all.equal(got_any, expected_any)) || !isTRUE(all.equal(got_all, expected_all)) ||
          (in_c && !is.logical(.Call(hutilscpp:::Canys, e, environment(), TRUE, na.rm, 1L)))) {
        message("mismatch: ", deparse(e), " na.rm = ", na.rm,
                "\n  x = ", deparse(head(x, 8)), "\n  y = ", deparse(head(y, 8)))
        bad <- bad + 1L
      }
    }
  }
  bad
}
in_mismatches <- function(x, y, nThread = 1L) {
  mismatches(x, y, nThread, operators = "%in%", in_c = TRUE)
}
between_mismatches <- function(x, y, nThread = 1L) {
  mismatches(x, y, nThread, operators = "%between%", in_c = TRUE)
}

# Scalar right-hand sides: every type pairing, with NA, NaN, infinities, and
# doubles no integer can equal (or that lie beyond the integer range).
int_vals <- c(-2147483647L, -5L, -1L, 0L, 1L, 5L, 2147483647L, NA)
dbl_vals <- c(-Inf, -2147483648.5, -2147483647, -5.5, -0.5, 0, 0.5, 1, 5, 5.5,
              2147483647, 2147483647.5, Inf, NA, NaN)
lgl_vals <- c(TRUE, FALSE, NA)
lhs <- list(int = int_vals, dbl = dbl_vals, lgl = lgl_vals,
            int_no_na = c(-5L, 0L, 5L), dbl_no_na = c(-5.5, 0, 5))
for (x in lhs) {
  for (y in c(as.list(int_vals), as.list(dbl_vals), as.list(lgl_vals))) {
    expect_equal(mismatches(x, y), 0L)
    expect_equal(mismatches(y, x), 0L)  # scalar on the left
  }
}

# Same-length vectors, mixing types and missing values
set.seed(4)
for (tx in c("int", "dbl", "lgl")) {
  for (ty in c("int", "dbl", "lgl")) {
    pool <- function(t) switch(t, int = int_vals, dbl = dbl_vals, lgl = lgl_vals)
    x <- sample(pool(tx), 50, replace = TRUE)
    y <- sample(pool(ty), 50, replace = TRUE)
    expect_equal(mismatches(x, y), 0L)
    expect_equal(mismatches(x[!is.na(x)], y[!is.na(x)]), 0L)
  }
}

# The deciding element or the only NA at block boundaries (blocks are 1024)
for (n in c(1023L, 1024L, 1025L, 3000L)) {
  for (pos in unique(c(1L, 1023L, 1024L, 1025L, 2048L, 2049L, n))) {
    if (pos > n) next
    xi <- integer(n); xi[pos] <- 7L
    xd <- double(n); xd[pos] <- 7
    expect_equal(mismatches(xi, 3L), 0L)
    expect_equal(mismatches(xd, 3), 0L)
    expect_equal(mismatches(xi, integer(n)), 0L)
    expect_equal(mismatches(xd, xi * 0L), 0L)
    xi[pos] <- NA
    xd[pos] <- NaN
    expect_equal(mismatches(xi, 3L), 0L)
    expect_equal(mismatches(xd, 3), 0L)
    expect_equal(mismatches(xd, integer(n)), 0L)
    # The only missing value is in the other operand, and nothing else
    # decides the answer (so the result is NA unless na.rm = TRUE)
    xi[pos] <- NA
    xd[pos] <- NA
    xi[-pos] <- 0L
    xd[-pos] <- 0
    expect_equal(mismatches(double(n), xi), 0L)
    expect_equal(mismatches(xi * 0, integer(n)), 0L)
    expect_equal(mismatches(integer(n), xi), 0L)
    expect_equal(mismatches(double(n), xd), 0L)
    expect_equal(mismatches(integer(n), xd), 0L)
  }
}

# Empty operands: any() is FALSE and all() is TRUE
expect_equal(mismatches(integer(0), 1L), 0L)
expect_equal(mismatches(1:3, double(0)), 0L)

# Multithreaded path (at least 262,144 elements), with the deciding element in
# the serial prefix, in a later chunk, at the end, or absent; with a late NA.
nt <- tryCatch(hutilscpp:::check_omp(2L), error = function(e) 1L)
N <- 300000L
for (pos in c(NA, 5L, 200000L, N)) {
  for (na_pos in c(NA, 10L, N - 1L)) {
    x <- integer(N)
    if (!is.na(pos)) x[pos] <- 7L
    if (!is.na(na_pos)) x[na_pos] <- NA
    expect_equal(mismatches(x, 3L, nThread = nt), 0L)
    expect_equal(mismatches(as.double(x), 3.5, nThread = nt), 0L)
    expect_equal(mismatches(x, integer(N), nThread = nt), 0L)
  }
}

# Not of the form `x <op> y`, or inputs left to base R: same answers,
# warnings, and errors as base R
chr <- c("a", "b", NA)
fct <- factor(c("a", "b"))
dt <- as.Date("2020-01-01") + 0:2
m <- matrix(1:4, 2)
expect_equal(anys(chr == "b"), any(chr == "b"))
expect_equal(alls(chr != "z"), all(chr != "z"))
expect_equal(alls(chr != "z", na.rm = TRUE), all(chr != "z", na.rm = TRUE))
expect_equal(anys(fct == "b"), any(fct == "b"))
expect_warning(anys(fct > "a"))
expect_true(alls(dt > as.Date("2019-12-31")))
expect_true(anys(dt > "2020-01-02"))
expect_equal(anys(1:6 > 1:2), any(1:6 > 1:2))
expect_warning(anys(1:6 > 1:4), "multiple")
expect_true(anys(1:6 %in% 3))
expect_false(alls(is.na(c(1, NA))))
expect_true(is.na(anys(c(FALSE, NA))))
expect_false(anys(c(FALSE, NA), na.rm = TRUE))
expect_true(alls(m > 0))
expect_equal(anys(m == 4:1), any(m == 4:1))
expect_true(anys(m == c(9L, 2L, 9L, 9L)))
expect_true(anys(m > t(m)))
expect_error(anys(m > matrix(1:4, 4)), "non-conformable")
expect_error(anys(matrix(1) > 1:3), "dims")
expect_error(anys(1:3 > matrix(1)), "dims")
expect_true(anys(as.raw(1:3) > as.raw(2)))
expect_false(anys(NULL > 1))
expect_true(alls(c(a = 1, b = 2) > 0))
expect_true(anys(zz > 3, .env = list(zz = 1:5)))
expect_error(anys(1 > 0, na.rm = NA), "na.rm")
expect_error(alls(1 > 0, na.rm = c(TRUE, FALSE)), "na.rm")

# Operands are evaluated once, whether compared in C or by base R, and only
# when the operator is a comparison (so && keeps its short-circuit).
calls <- 0L
f <- function(v) {
  calls <<- calls + 1L
  v
}
for (e in list(quote(f(1:5) > f(3L)), quote(f(chr) == f("a")),
               quote(f(1:6) > f(1:2)), quote(f(1:6) %in% f(3L)))) {
  calls <- 0L
  eval(substitute(anys(E), list(E = e)))
  expect_equal(calls, 2L)
}
expect_true(anys(is.null(NULL) || stop("evaluated")))

# Evaluated in the caller's frame, including through another function
g <- function(w) anys(w > 3)
expect_true(g(1:5))
h <- function(expr) alls(expr)
v <- 1:5
expect_true(h(v > 0))
local({
  v <- -1
  expect_false(alls(v > 0))
})

# %in% ----------------------------------------------------------------------
# match() semantics: NA matches NA (integer or double), NaN matches NaN, NA
# never matches NaN, -0 matches 0, logical compares as integer.
in_vals <- list(1L, 0L, NA_integer_, 2147483647L, 1, 0, -0, NA_real_, NaN, 0.5,
                Inf, TRUE, FALSE, NA)
for (a in in_vals) {
  for (b in in_vals) {
    expect_equal(in_mismatches(a, b), 0L)
    expect_equal(in_mismatches(c(a, a), b), 0L)
    expect_equal(in_mismatches(a, c(b, 3L)), 0L)
    expect_equal(in_mismatches(rep(a, 1500), c(b, 3L)), 0L)   # set from the table
    expect_equal(in_mismatches(c(b, 3L), rep(a, 1500)), 0L)   # set from x
  }
}

# Every kind of set (a run of integers, a compact table, a hash of integers,
# a hash of doubles) against vectors of every type, either side the longer.
set.seed(5)
in_pools <- list(run = c(3L, 4L, 5L, NA), compact = c(-3L, 0L, 2L, 7L, NA),
                 wide = c(-2147483647L, 0L, 1000000L, 2147483647L, NA),
                 integral = c(-3, -0, 2, 7, NA, NaN), frac = c(-2.5, 0, 0.5, 7.25, Inf, NA, NaN),
                 lgl = c(TRUE, FALSE, NA))
draw <- function(pool, n) {
  v <- sample(pool[!is.na(pool)], n, replace = TRUE)
  if (runif(1) < 0.5) v[sample(n, max(1L, n %/% 10L))] <- sample(pool[is.na(pool)], 1)
  v
}
for (px in in_pools) {
  for (py in in_pools) {
    for (n in list(c(3L, 2000L), c(2000L, 3L), c(40L, 40L))) {
      x <- draw(px, n[1])
      y <- draw(py, n[2])
      expect_equal(in_mismatches(x, y), 0L)
      expect_equal(in_mismatches(x, unique(x)), 0L)          # every x is present
      expect_equal(in_mismatches(unique(x), x), 0L)
    }
  }
}

# The last value needed appears only in the final element, or never, at a
# block boundary or past the threaded threshold (262,144 elements).
nt <- tryCatch(hutilscpp:::check_omp(2L), error = function(e) 1L)
years <- 2000:2025
for (n in c(1025L, 300000L)) {
  tbl <- rep_len(years[-26], n)
  tbl[n] <- 2025L
  expect_equal(in_mismatches(years, tbl, nThread = nt), 0L)
  expect_equal(in_mismatches(years, tbl[-n], nThread = nt), 0L)
  expect_equal(in_mismatches(as.double(years), tbl, nThread = nt), 0L)
  expect_equal(in_mismatches(c(years, NA), tbl, nThread = nt), 0L)
  expect_equal(in_mismatches(tbl, years, nThread = nt), 0L)
  expect_equal(in_mismatches(tbl, c(2025L, 9999L), nThread = nt), 0L)
  expect_equal(in_mismatches(tbl, c(2025L, 2147483647L), nThread = nt), 0L)
  expect_equal(in_mismatches(as.double(tbl), c(2025.5, 2025), nThread = nt), 0L)
  expect_equal(in_mismatches(as.double(tbl), 2025, nThread = nt), 0L)
}
expect_true(alls(years %in% rep_len(years, 1e6)))
expect_false(alls(c(years, 2025.5) %in% rep_len(years, 1e6)))

# %notin% is always !(x %in% t): any(x %notin% t) is !all(x %in% t), and
# all(x %notin% t) is !any(x %in% t). The reference is defined here so the
# test does not depend on which %notin% is attached.
`%notin%` <- function(x, table) !(x %in% table)
for (px in in_pools) {
  for (py in in_pools) {
    x <- draw(px, 30L)
    y <- draw(py, 2000L)
    expect_equal(mismatches(x, y, operators = "%notin%", in_c = TRUE), 0L)
    expect_equal(mismatches(y, x, operators = "%notin%", in_c = TRUE), 0L)
  }
}
expect_false(anys(rep_len(years, 1e5) %notin% years))
expect_true(anys(c(rep_len(years, 1e5), 1999L) %notin% years))
rm(`%notin%`)

# %between% -----------------------------------------------------------------
# data.table semantics: lower <= x <= upper, exactly (an integer x is not
# rounded against fractional bounds); a missing bound is no bound; missing x is NA.
bw_bounds <- list(c(1, 3), c(1.5, 3.5), c(-2.5, -0.5), c(3, 1), c(NA, 2), c(2, NA),
                  c(NA, NA), c(NaN, 2), c(-Inf, Inf), c(-3e9, 3e9), c(2147483647.5, 3e9),
                  c(2L, 4L), c(NA_integer_, 3L), c(TRUE, TRUE), c(-0, 0))
bw_x <- list(c(-3L, 0L, 1L, 2L, 3L, 5L, NA), c(-2147483647L, 2147483647L, 0L),
             c(-3, -0.5, 0, 1, 1.5, 2, 3.5, 5, NA, NaN, Inf, -Inf))
for (x in bw_x) {
  for (b in bw_bounds) {
    expect_equal(between_mismatches(x, b), 0L)
    expect_equal(between_mismatches(x[!is.na(x)], b), 0L)
    expect_equal(between_mismatches(rep(x, 300), b), 0L)
  }
}
xb <- rep(2000L, 300000L)
for (pos in c(5L, 200000L, 300000L)) {
  x <- xb
  x[pos] <- 2030L
  expect_equal(between_mismatches(x, c(1999, 2025), nThread = nt), 0L)
  x[pos] <- NA
  expect_equal(between_mismatches(x, c(1999, 2025), nThread = nt), 0L)
}

# %between% with bounds R reads, classes, and masked operators ---------------
x <- 1:10
expect_true(anys(x %between% .(9.5, 20)))           # .() is read by %between% itself
lo <- 3
expect_false(alls(x %between% .(lo, 10)))
expect_equal(anys(x %between% list(rep(0, 10), 5)), any(x %between% list(rep(0, 10), 5)))
expect_error(anys(x %between% c(1, 2, 3)))
expect_error(anys(c(TRUE, FALSE) %between% c(0, 1)))
# Operators are read by name: masking one does not change anys() / alls(),
# whether the C path answers or the operands are left to R.
masked <- function() {
  `%in%` <- function(x, table) rep(TRUE, length(x))
  `%notin%` <- function(x, table) rep(FALSE, length(x))
  `%between%` <- function(x, y) rep(FALSE, length(x))
  `>` <- function(e1, e2) rep(TRUE, length(e1))
  `==` <- function(e1, e2) rep(FALSE, length(e1))
  d <- as.Date("2020-01-01") + 0:3
  c(anys(1:3 %in% 99L), anys(1:3 %notin% 99L), alls(1:3 %between% c(1, 3)),
    alls(1:3 > 100L), anys(d == as.Date("2020-01-03")),
    anys(c("a", "b") %notin% "a"), alls(1:3 %between% .(1, 3)))
}
expect_equal(masked(), c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE))
# hutils' %notin% caches a hash on its table (fastmatch), which goes stale
# when the table is updated in place; anys() follows !(x %in% y) regardless.
if (requireNamespace("hutils", quietly = TRUE)) {
  stale <- function() {
    `%notin%` <- hutils::`%notin%`
    DT <- data.table(y = c(2000L, 2001L, 2002L))
    y <- DT[["y"]]
    was <- anys(2005L %notin% y)
    invisible(suppressWarnings(2005L %notin% y))
    DT[1L, y := 2005L]
    c(was, anys(2005L %notin% y), alls(2005L %notin% y), anys(2000L %notin% y))
  }
  expect_equal(stale(), c(TRUE, FALSE, FALSE, TRUE))
}
d <- as.Date("2020-01-01") + 0:3
expect_true(anys(d %in% as.Date("2020-01-03")))
expect_true(alls(factor(c("a", "b")) %in% c("a", "b")))
expect_true(anys(c(1, 3) %in% list(1, 2)))
expect_false(anys(1:3 %in% NULL))
expect_true(alls(integer(0) %in% 1:3))
expect_false(alls(1:3 %in% integer(0)))
calls <- character(0)
g <- function(tag, v) {
  calls <<- c(calls, tag)
  v
}
anys(g("x", 1:5) %in% g("y", 3L))
expect_equal(calls, c("x", "y"))
calls <- character(0)
anys(g("x", 1:5) %between% g("y", c(2, 3)))
expect_equal(calls, c("x", "y"))
