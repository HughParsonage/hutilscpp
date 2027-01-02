library(hutilscpp)

first_true <- function(x) {
  pos <- which(x)
  if (length(pos)) pos[[1L]] else 0L
}

check_membership <- function(x, y, group, keys = y) {
  inside <- x %in% keys
  missing <- unname(base::setdiff(keys, x))
  n_outside <- sum(!inside)
  first_outside <- first_true(!inside)
  counts <- tabulate(match(x, unique(keys)), nbins = length(unique(keys)))
  rows <- lapply(unique(group), function(g) x[group %in% g])

  expect_identical(setsubset(x, y), all(inside))
  expect_identical(setcovers(x, y), all(keys %in% x))
  expect_identical(setoverlaps(x, y), any(inside))
  expect_identical(setdisjoint(x, y), !any(inside))
  expect_identical(setequal_int(x, y), base::setequal(x, keys))
  expect_identical(first_in(x, y), first_true(inside))
  expect_identical(first_not_in(x, y), first_outside)
  expect_identical(count_in(x, y), sum(inside))
  expect_identical(count_not_in(x, y), n_outside)
  expect_identical(setmissing(x, y), missing)
  expect_identical(setcheck(x, y), list(n_outside = n_outside,
                                       first_outside = first_outside, missing = missing))
  expect_identical(setcounts(x, y), list(counts = counts, n_outside = n_outside))
  expect_identical(setcovers_by(x, group, y), vapply(rows, function(z) all(keys %in% z), FALSE))
  expect_identical(setequal_by(x, group, y), vapply(rows, function(z) base::setequal(z, keys), FALSE))
}

set.seed(660L)
imax <- .Machine$integer.max
extremes <- as.integer(c(-imax, imax, NA, -1, 0, 1, 1000000, 3000000, -2000000, -9000000))
pools <- list(extremes, c(-32:33, NA_integer_), seq.int(-700000L, 700000L, by = 10000L),
              1:4, 1L, integer())
draw <- function(x, n) x[sample.int(length(x), if (length(x)) n else 0L, replace = TRUE)]
for (i in seq_len(120L)) {
  pool <- pools[[(i - 1L) %% length(pools) + 1L]]
  x <- draw(pool, sample.int(160L, 1L) - 1L)
  y <- draw(pool, sample.int(150L, 1L) - 1L)
  if (i %% 7L == 0L) y <- integer()
  if (i %% 9L == 0L) {
    names(x) <- sprintf("x%d", seq_along(x))
    names(y) <- sprintf("y%d", seq_along(y))
  }
  group <- draw(c(7L, NA_integer_, 1L, 12L), length(x))
  check_membership(x, y, group)
  expect_identical(alls(x %in% y), all(x %in% y))
  expect_identical(anys(x %notin% y), any(!x %in% y))
}

for (n in c(1L, 2L, 3L, 4L, 63L, 64L, 65L, 4096L)) {
  y <- seq_len(n)
  x <- c(y, y, 0L, NA_integer_)
  g <- rep(c(7L, NA_integer_), each = n + 1L)
  check_membership(x, y, g)
  check_membership(x, setrange(n, 1L), g, rev(y))
  check_membership(y, rep(y[c(seq.int(n), 1L)], 2L), rep(3L, n))
  check_membership(y, sample(rep(y, 2L)), rep(3L, n))
}
check_membership(integer(), integer(), integer())
check_membership(1L, integer(), NA_integer_)
check_membership(integer(), setrange(100, 90), integer(), 100:90)
check_membership(c(1L, 2L, 2L, 4L, 5L), c(1L, 2L, 2L, 4L, 5L), 1:5)
expect_false(setcovers(c(2:64, 65L), 1:64))
expect_false(setcovers(c(2:64, 65L), setrange(1, 64)))
expect_false(setoverlaps(65L, c(1L, 2L, 4L, 7L, 64L)))
odd_keys <- seq.int(1L, 63L, by = 2L)
expect_false(setcovers(c(rep(odd_keys[-1L], 2L), 65L), odd_keys))
edge_keys <- c(NA_integer_, seq.int(-imax, -imax + 5L))
check_membership(c(edge_keys, imax), edge_keys, rep(NA_integer_, 8L))
expect_false(setcovers(c(2:63, 65L), c(1:63, 65L)[-2L]))
expect_false(setsubset(2L, c(1L, 3L)))
expect_false(setcovers(c(1L, 2L, 2L, 4L, 5L), 1:5))
expect_identical(setmissing(1:4, c(15L, 6L, 5L, 6L, NA_integer_)),
                 c(15L, 6L, 5L, NA_integer_))
expect_identical(setcounts(c(20L, 99L, 10L, 20L, 99L), c(20L, 30L, 20L, 10L)),
                 list(counts = c(2L, 0L, 1L), n_outside = 2L))
expect_identical(setcheck(c(20L, 99L, 10L, 20L, 99L), c(20L, 30L, 20L, 10L)),
                 list(n_outside = 2L, first_outside = 2L, missing = 30L))

extent <- setrange(imax, -imax)
expect_true(setsubset(c(-imax, imax, 0L), extent))
expect_false(setsubset(c(-imax, NA_integer_, imax), extent))
expect_false(setcovers(1:100, extent))
expect_false(setequal_int(1:100, extent))
expect_identical(first_not_in(c(-imax, imax, NA_integer_), extent), 3L)
expect_identical(count_in(c(-imax, imax, NA_integer_), extent), 2L)
if (.Machine$sizeof.pointer < 8L) {
  expect_error(setmissing(integer(), extent),
               "`y` required a result of length 4294967295, but the maximum 'integer' result length on this platform is 1073741823")
}
if (getRversion() >= "4.0.0" && .Machine$sizeof.pointer >= 8L) {
  long <- (-imax):imax
  if (is.integer(long) && length(long) > imax) {
    expect_false(is_permutation(long))
    expect_identical(first_in(long, -imax), 1L)
    expect_identical(count_not_in(long, integer()), length(long))
    expect_identical(setcounts(long, integer()), list(counts = integer(), n_outside = length(long)))
  }
}
expect_identical(first_in(seq_len(2^22), 1L), 1L)
expect_identical(first_in(seq_len(2^16), 65536L), 65536L)
expect_identical(first_not_in(seq_len(2^16), setrange(1, 65535)), 65536L)
expect_identical(alls(2L %in% setrange(1, 3)), all(2L %in% setrange(1, 3)))

x <- c(rep_len(1:65, 100000L), 99L, 99L)
expect_true(setcovers(x, 1:65))
expect_false(setequal_int(x, 1:65))
expect_identical(setcheck(x, 1:65),
                 list(n_outside = 2L, first_outside = 100001L, missing = integer()))
x <- rep_len(1:64, 100000L)
expect_false(setequal_int(x, 1:65))
expect_identical(setcheck(x, 1:65),
                 list(n_outside = 0L, first_outside = 0L, missing = 65L))
keys <- seq.int(-2000000L, 5000000L, by = 1000000L)
x <- c(rep.int(keys[1L], 65536L), rep.int(keys[2L], 400000L), keys[-(1:2)])
nt <- tryCatch(hutilscpp:::check_omp(4L), error = function(e) {
  tryCatch(hutilscpp:::check_omp(2L), error = function(e) 1L)
})
for (i in seq_len(10L)) {
  for (k in list(keys, as.double(keys))) {
    expect_true(alls(k %in% x, nThread = nt))
    expect_false(alls(k %in% x[-length(x)], nThread = nt))
    expect_false(anys(k %notin% x, nThread = nt))
  }
}
# Distinct out-of-range keys can share the same low offset bits.
expect_false(alls(1:64 %in% c(rep_len(2:64, 300000L), 65L), nThread = nt))

# Exercise the block and tail paths for each domain representation. Place
# outsiders before and after coverage, and keep some rows valid after coverage.
fixed_keys <- list(7L, c(-2000000L, NA_integer_), c(0L, 2L, NA_integer_),
                   c(3L, NA_integer_, 31L, -1000L))
narrow_table <- c(5L, 1L, 64L, 7L, 26L, 2L)
byte_table <- seq.int(1L, 131L, by = 2L)
byte_hash <- c(0L, NA_integer_, seq.int(100000L, 6400000L, by = 100000L))
word_table <- seq.int(1L, 70001L, by = 2L)
word_hash <- c(0L, NA_integer_, seq.int(1000L, 22000000L, by = 1000L))
domains <- c(fixed_keys, list(narrow_table, byte_table, byte_hash, word_table,
                             word_hash, 1:128, 1:65537))
for (y in domains) {
  outsider <- -2147483647L
  valid <- rep_len(y, length(y) + 2051L)
  early_outside <- c(outsider, valid, outsider, outsider)
  late_outside <- c(valid, outsider, outsider)
  expect_true(setsubset(valid, y))
  expect_true(setequal_int(valid, y))
  expect_false(setequal_int(early_outside, y))
  expect_false(setequal_int(late_outside, y))
  expect_identical(first_in(early_outside, y), 2L)
  expect_identical(first_not_in(late_outside, y), length(valid) + 1L)
  expect_identical(count_not_in(early_outside, y), 3L)
  expect_identical(setcheck(early_outside, y),
                   list(n_outside = 3L, first_outside = 1L, missing = integer()))
  expect_identical(setcheck(late_outside, y),
                   list(n_outside = 2L, first_outside = length(valid) + 1L, missing = integer()))
  expect_identical(setmissing(integer(), y), y)
  expect_identical(setmissing(y[-length(y)], y), tail(y, 1L))
  expect_identical(setcounts(late_outside, y),
                   list(counts = tabulate(match(valid, y), length(y)), n_outside = 2L))
  group <- rep.int(NA_integer_, length(late_outside))
  expect_true(setcovers_by(late_outside, group, y))
  expect_false(setequal_by(late_outside, group, y))
}

# The final coverage bit can first appear in a later block. Repeated claims
# after the serial prefix exercise both byte and packed marks in parallel.
for (y in c(fixed_keys[-1L], list(narrow_table, 1:64))) {
  prefix <- rep_len(y[-length(y)], 3072L)
  expect_true(setcovers(c(prefix, tail(y, 1L)), y))
  expect_false(setcovers(prefix, y))
}
for (y in list(word_table, word_hash)) {
  x <- c(rep.int(y[1L], 65536L), rep.int(y[2L], 300000L), y[-(1:2)])
  for (i in seq_len(6L)) {
    expect_true(alls(y %in% x, nThread = nt))
    expect_false(alls(y %in% x[-length(x)], nThread = nt))
  }
}
y <- seq_len(65537L)
expect_true(alls(y %in% rep_len(y, 300000L), nThread = nt))

descending <- 8193L:1L
expect_identical(setmissing(integer(), descending), descending)
expect_identical(setmissing(integer(), rep_len(c(2L, 60L, 9L), 9000L)), c(2L, 60L, 9L))
expect_identical(setmissing(integer(), setrange(1L, 65537L)), 1:65537)
expect_identical(setmissing(2L, setrange(1L, 65537L)), c(1L, 3:65537))
expect_identical(setcounts(c(8193L, 2L, 2L), descending)$counts,
                 c(1L, integer(8190L), 2L, 0L))
# Missing-key emission crosses a resident scan window on a large descriptor.
last_key <- 16777218L
missing <- setmissing(c(1L, last_key), setrange(1L, last_key))
expect_identical(length(missing), last_key - 2L)
expect_identical(missing[c(1L, length(missing))], c(2L, last_key - 1L))
rm(missing)

y <- 1:65
group <- c(rep.int(1L, length(y)), 2:4098)
x <- c(y, rep.int(1L, length(group) - length(y)))
expect_identical(setequal_by(x, group, y), c(TRUE, rep.int(FALSE, 4097L)))
expect_false(setequal_by(1:4, rep.int(1L, 4L), setrange(1L, 5L)))

# Both a resized double hash and a mixed scan across compact integer regions.
numeric_keys <- c(-2147483648, seq_len(130L) + 0.5, NaN, NA_real_)
numeric_rows <- c(rev(numeric_keys), rep(numeric_keys, 20L))
expect_true(alls(numeric_keys %in% numeric_rows))
expect_false(alls(numeric_rows %in% c(numeric_keys[-1L], 0L)))
expect_true(alls(1:8193 %in% as.double(0:9000)))
expect_true(anys(1:10000 %in% 9000))
expect_false(anys(1:10000 %in% 9000.5))
expect_true(alls(numeric() %in% 1L))
expect_false(anys(1L %in% numeric()))
expect_false(alls(1L %in% numeric()))
nt_many <- tryCatch(hutilscpp:::check_omp(6L), error = function(e) 1L)
expect_true(alls(rep_len(1:26, 262144L) %in% 1:26, nThread = nt_many))
expect_true(alls((base::`%in%`)(1:3, 1:3)))

x <- rep(1:130, each = 4L)
g <- rep(c(8L, 100000L, NA_integer_, -3L), times = 130L)
x[length(x) - 1L] <- 999L
x <- c(x, 999L, 2L)
g <- c(g, 8L, 501L)
check_membership(x, 1:130, g)
check_membership(x, setrange(1, 130), g, 1:130)
check_membership(x, 1:32, g)

expect_true(is_permutation(integer()))
expect_true(is_permutation(65536L:1L))
expect_true(is_permutation(c(b = 2L, a = 1L)))
expect_false(is_permutation(c(2L, 2L)))
expect_false(is_permutation(c(1L, NA_integer_)))
expect_false(is_permutation(c(1L, 3L)))
expect_identical(first_duplicate_or_invalid(integer(), 0), 0L)
expect_identical(first_duplicate_or_invalid(c(1L, 2L), 3), 0L)
expect_identical(first_duplicate_or_invalid(c(3L, 2L), imax), 0L)
expect_identical(first_duplicate_or_invalid(c(1L, 2L, 1L, NA_integer_), imax), 3L)
expect_identical(first_duplicate_or_invalid(c(1L, NA_integer_, 1L), 2), 2L)
expect_identical(first_duplicate_or_invalid(c(1L, 2L), 1), 2L)
expect_identical(first_duplicate_or_invalid(1L, 0), 1L)
expect_identical(first_duplicate_or_invalid(seq_len(2^16), 65535), 65536L)
for (i in seq_len(50L)) {
  k <- sample.int(30L, 1L) - 1L
  x <- draw(c(NA_integer_, -1L, seq_len(30L)), i %% 10L)
  expect_identical(first_duplicate_or_invalid(x, k),
                   first_true(duplicated(x) | !(x %in% seq_len(k))))
  expect_identical(is_permutation(x), identical(sort(x, na.last = TRUE), seq_along(x)))
}

error_message <- function(expr) {
  tryCatch({
    force(expr)
    NA_character_
  }, error = conditionMessage)
}

bad_vectors <- list(
  list(1, "was type 'double'"),
  list(TRUE, "was type 'logical'"),
  list(factor("a"), "had class 'factor'"),
  list(matrix(1L), "had a `dim` attribute"),
  list(array(1L), "had a `dim` attribute"),
  list(structure(1L, class = "custom"), "had class 'custom'"),
  list(NULL, "was type 'NULL'"),
  list("1", "was type 'character'"),
  list(list(1L), "was type 'list'"),
  list(asS4(1L), "was an S4 object")
)
for (case in bad_vectors) {
  bad <- case[[1L]]
  observed <- case[[2L]]
  expect_identical(error_message(setsubset(bad, 1L)),
                   paste0("`x` ", observed, ", but must be a plain integer vector."))
  expect_identical(error_message(setcounts(1L, bad)),
                   paste0("`y` ", observed, ", but must be a plain integer vector or a `setrange()` descriptor."))
  expect_identical(error_message(setequal_by(1L, bad, 1L)),
                   paste0("`group` ", observed, ", but must be a plain integer vector."))
  expect_identical(error_message(is_permutation(bad)),
                   paste0("`x` ", observed, ", but must be a plain integer vector."))
}
for (bad in list(structure(1L, extra = TRUE), structure(c(a = 1L), extra = TRUE))) {
  expect_identical(error_message(setsubset(bad, 1L)),
                   "`x` had attribute 'extra', but must be a plain integer vector. Plain integer vectors may only have names.")
}
expect_identical(error_message(setcovers_by(1:2, 1L, 1L)),
                 "`group` had length 1 and `x` had length 2, but they must have the same length.")
expect_identical(error_message(first_in(setrange(1, 2), 1L)),
                 "`x` was a `setrange()` descriptor, but must be a plain integer vector.")

descriptor_class <- class(setrange(1L, 2L))
bad_descriptors <- list(
  list(structure(NA_integer_, class = descriptor_class),
       "had length 1, but a `setrange()` descriptor must have two endpoints."),
  list(structure(c(1, 2), class = descriptor_class),
       "was type 'double', but a `setrange()` descriptor must have integer endpoints."),
  list(structure(1:2, class = c("subclass", descriptor_class)),
       "had 2 classes, but must have the single class returned by `setrange()`."),
  list(structure(matrix(1:2), class = descriptor_class),
       "had a `dim` attribute, but a `setrange()` descriptor must be a vector without dimensions."),
  list(asS4(setrange(1L, 2L)), "was an S4 object, but a `setrange()` descriptor must be an S3 integer vector."),
  list(structure(c(NA_integer_, 2L), class = descriptor_class),
       "had NA at its first endpoint, but a `setrange()` descriptor must have non-missing endpoints."),
  list(structure(c(1L, NA_integer_), class = descriptor_class),
       "had NA at its second endpoint, but a `setrange()` descriptor must have non-missing endpoints."),
  list(structure(c(NA_integer_, NA_integer_), class = descriptor_class),
       "had NA at its first endpoint, but a `setrange()` descriptor must have non-missing endpoints.")
)
for (case in bad_descriptors) {
  expect_identical(error_message(setsubset(1L, case[[1L]])), paste("`y`", case[[2L]]))
}

bad_scalars <- list(
  list(NA, "was type 'logical'"), list(NA_integer_, "was NA"), list(NA_real_, "was NA"),
  list(NaN, "was NaN"), list(Inf, "was Inf"), list(-Inf, "was -Inf"),
  list(1.2, "was 1.2"), list(-2147483648, "was -2147483648"), list(2147483648, "was 2147483648"),
  list(TRUE, "was type 'logical'"), list(list(1), "was type 'list'"), list("1", "was type 'character'"),
  list(1:2, "had length 2"), list(integer(), "had length 0")
)
for (case in bad_scalars) {
  bad <- case[[1L]]
  observed <- case[[2L]]
  range_requirement <- ", but must be a single whole number from -2147483647 through 2147483647."
  expect_identical(error_message(setrange(bad, 1L)), paste0("`from` ", observed, range_requirement))
  expect_identical(error_message(setrange(1L, bad)), paste0("`to` ", observed, range_requirement))
  expect_identical(error_message(first_duplicate_or_invalid(1L, bad)),
                   paste0("`k` ", observed, ", but must be a single whole number from 0 through 2147483647."))
}
expect_identical(error_message(setrange(factor("a"), 1L)),
                 "`from` had class 'factor', but must be one unclassed numeric value without dimensions.")
expect_identical(error_message(setrange(1L, matrix(1L))),
                 "`to` had a `dim` attribute, but must be one unclassed numeric value without dimensions.")
expect_identical(error_message(first_duplicate_or_invalid(1L, asS4(1L))),
                 "`k` was an S4 object, but must be one unclassed numeric value without dimensions.")
expect_identical(error_message(first_duplicate_or_invalid(1L, -1)),
                 "`k` was -1, but must be a single whole number from 0 through 2147483647.")

expect_identical(error_message(alls(1L %in% 1L, na.rm = 1L)),
                 "`na.rm` was type 'integer', but must be one TRUE or FALSE value.")
expect_identical(error_message(alls(1L %in% 1L, na.rm = c(TRUE, FALSE))),
                 "`na.rm` had length 2, but must be one TRUE or FALSE value.")
expect_identical(error_message(anys(1L %in% 1L, na.rm = NA)),
                 "`na.rm` was NA, but must be TRUE or FALSE.")
