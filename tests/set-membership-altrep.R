run_membership_altrep_tests <- function() {
  build <- tempfile("membership-altrep-")
  dir.create(build)
  source <- "membership_altrep.c"
  stopifnot(file.copy(file.path("fixtures", source), build))
  old <- setwd(build)
  on.exit(setwd(old))
  # R CMD check sets a relative startup file for its test processes.
  r_tests <- Sys.getenv("R_TESTS", unset = NA_character_)
  Sys.unsetenv("R_TESTS")
  on.exit(if (!is.na(r_tests)) Sys.setenv(R_TESTS = r_tests), add = TRUE)
  compiled <- system2(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", source),
                      stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(compiled, "status"))) {
    stop(paste(compiled, collapse = "\n"))
  }
  dll <- dyn.load(paste0("membership_altrep", .Platform$dynlib.ext))
  symbol <- getNativeSymbolInfo("membership_fixture", dll)
  fixture <- function(n, limit = 0L, logical = FALSE) {
    .Call(symbol, as.double(n), limit, logical)
  }

  # The x and group inputs return different portions of each requested region.
  # Every fetched row must retain the correct position and group.
  n <- 9003L
  x <- fixture(n, 5L)
  group <- fixture(n, 13L)
  stopifnot(
    identical(hutilscpp::first_in(x, 7L), 7L),
    identical(hutilscpp::count_in(x, 1L), 1287L),
    identical(hutilscpp::setequal_by(x, group, c(1L, 2L)), rep.int(FALSE, 7L)),
    identical(hutilscpp::setcovers_by(x, group, 1L), seq_len(7L) == 1L),
    identical(hutilscpp::setcovers_by(x, group, hutilscpp::setrange(1L, 65L)), rep.int(FALSE, 7L)),
    identical(hutilscpp::setcounts(x, c(7L, 1L)),
              list(counts = c(1286L, 1287L), n_outside = n - 2573L))
  )

  lgl <- fixture(n, 11L, logical = TRUE)
  stopifnot(
    hutilscpp::alls(fixture(3L, 2L, logical = TRUE) %in% c(0L, 1L, NA_integer_, 4L)),
    hutilscpp::anys(lgl %in% NA_integer_),
    hutilscpp::alls(lgl %in% c(0, 1, NA_real_)),
    hutilscpp::alls(lgl %in% rep(c(0L, 1L, NA_integer_), n))
  )

  for (limit in c(-1L, -2L)) {
    x <- fixture(5L, limit)
    integer_error <- tryCatch(hutilscpp::first_in(x, 1L), error = identity)
    numeric_error <- tryCatch(hutilscpp::anys(x %in% c(1, 2)), error = identity)
    for (err in list(integer_error, numeric_error)) {
      stopifnot(inherits(err, "error"),
                grepl("Unable to read an integer vector region", conditionMessage(err), fixed = TRUE))
    }
  }

  if (.Machine$sizeof.pointer >= 8L) {
    # A constant region provider keeps both overflow cases bounded in memory.
    # The final row matches 8 and all preceding rows match 7.
    n <- as.double(.Machine$integer.max) + 3
    x <- fixture(n)
    stopifnot(
      identical(hutilscpp::first_not_in(x, 7L), n),
      identical(hutilscpp::setcounts(x, c(8L, 7L, 9L)),
                list(counts = c(1, n - 1, 0), n_outside = 0L)),
      identical(hutilscpp::setcounts(x, c(8L, 9L)),
                list(counts = c(1L, 0L), n_outside = n - 1))
    )
  }
}

if (getRversion() >= "4.0.0") run_membership_altrep_tests()
