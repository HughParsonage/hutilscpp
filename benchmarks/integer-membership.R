# Usage from the repository root. Install the baseline and revision into
# separate libraries, then call this script once with each library on R_LIBS.
# Rscript benchmarks/integer-membership.R pr66 /tmp/pr66.csv
# Rscript benchmarks/integer-membership.R revised /tmp/revised.csv
suppressPackageStartupMessages(library(hutilscpp))

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, args[1L] %in% c("pr66", "revised"))
revised <- args[1L] == "revised"
stopifnot(revised == exists("setsubset", asNamespace("hutilscpp"), inherits = FALSE))
n <- as.integer(Sys.getenv("MEMBERSHIP_ROWS", 2^22))
iterations <- as.integer(Sys.getenv("MEMBERSHIP_ITERATIONS", 15L))
threads <- as.integer(strsplit(Sys.getenv("MEMBERSHIP_THREADS", "1,4"), ",", fixed = TRUE)[[1L]])
cases <- Sys.getenv("MEMBERSHIP_CASES")
methods <- Sys.getenv("MEMBERSHIP_METHODS", "all")
selected <- strsplit(Sys.getenv("MEMBERSHIP_SELECT"), ",", fixed = TRUE)[[1L]]
stopifnot(methods %in% c("all", "native", "base"))
stopifnot(n >= 8192L, iterations >= 1L, all(threads >= 1L))
if (max(threads) > 1L) stopifnot(hutilscpp:::has_openmp())

cat(R.version.string, "\n")
cat(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CC"), stdout = TRUE), "\n")
cat(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CFLAGS"), stdout = TRUE), "\n")
cat("OpenMP:", hutilscpp:::has_openmp(), "threads:", threads,
    "rows:", n, "iterations:", iterations, "methods:", methods, "\n")
cat("Package library:", find.package("hutilscpp"), "\n")

results <- list()
include <- function(case, query) {
  !length(selected) || paste(case, query, sep = "/") %in% selected
}

measure <- function(case, query, method, threads, f, expected) {
  large_base <- cases == "scale" && method == "base"
  if (!large_base && !identical(f(), expected)) {
    stop(sprintf("Incorrect result for %s / %s / %s", case, query, method))
  }
  profile <- tempfile()
  Rprofmem(profile)
  checked <- tryCatch(f(), finally = Rprofmem(NULL))
  if (large_base && !identical(checked, expected)) {
    stop(sprintf("Incorrect result for %s / %s / %s", case, query, method))
  }
  lines <- readLines(profile, warn = FALSE)
  unlink(profile)
  allocations <- as.numeric(sub(" .*", "", lines[grepl("^[0-9]+ ", lines)]))
  if (large_base) {
    # Collect between multi-gigabyte calls. Collection inside a call still
    # contributes to its elapsed time.
    seconds <- stats::median(replicate(iterations, system.time(f())[["elapsed"]]))
  } else {
    run <- bench::mark(f(), iterations = iterations, check = FALSE,
                       memory = FALSE, filter_gc = FALSE)
    seconds <- as.numeric(run$median)
  }
  results[[length(results) + 1L]] <<- data.frame(
    build = args[1L], case = case, query = query, method = method, threads = threads,
    median_s = seconds, alloc_bytes = sum(allocations),
    largest_alloc_bytes = max(c(0, allocations))
  )
  if (cases == "scale") {
    cat(case, query, method, threads, sprintf("%.7g s\n", seconds))
    flush.console()
    write.csv(do.call(rbind, results), args[2L], row.names = FALSE)
  }
}

first_true <- function(in_set) match(TRUE, in_set, nomatch = 0L)

compare <- function(case, x, y, query, range = NULL, expected = NULL) {
  if (!include(case, query)) return(invisible(NULL))
  force(x)
  force(y)
  if (query == "subset") {
    base <- function() all(x %in% y)
    expr <- function() alls(x %in% y, nThread = nt)
    direct <- function() setsubset(x, lookup)
  } else if (query == "covers") {
    base <- function() all(y %in% x)
    expr <- function() alls(y %in% x, nThread = nt)
    direct <- function() setcovers(x, lookup)
  } else if (query == "overlaps") {
    base <- function() any(x %in% y)
    expr <- function() anys(x %in% y, nThread = nt)
    direct <- function() setoverlaps(x, lookup)
  } else if (query == "disjoint") {
    base <- function() !any(x %in% y)
    expr <- function() alls(x %notin% y, nThread = nt)
    direct <- function() setdisjoint(x, lookup)
  } else if (query == "equal") {
    base <- function() base::setequal(x, y)
    expr <- function() alls(x %in% y, nThread = nt) && alls(y %in% x, nThread = nt)
    reverse <- function() alls(y %in% x, nThread = nt) && alls(x %in% y, nThread = nt)
    direct <- function() setequal_int(x, lookup)
  } else if (query == "diagnose") {
    base <- function() {
      inside <- x %in% y
      keys <- unique(y)
      list(n_outside = length(x) - sum(inside), first_outside = match(FALSE, inside, nomatch = 0L),
           missing = unname(keys[!keys %in% x]))
    }
    direct <- function() setcheck(x, lookup)
  } else if (query == "counts") {
    base <- function() {
      keys <- unique(y)
      ranks <- match(x, keys, nomatch = 0L)
      list(counts = tabulate(ranks, nbins = length(keys)), n_outside = sum(ranks == 0L))
    }
    direct <- function() setcounts(x, lookup)
  }
  if (is.null(expected)) expected <- base()
  expression_query <- query %in% c("subset", "covers", "overlaps", "disjoint", "equal")
  if (methods != "native" && (revised || expression_query)) {
    measure(case, query, "base", 1L, base, expected)
  }
  lookup <- y
  if (revised && methods != "base") {
    measure(case, query, "direct", 1L, direct, expected)
    if (!is.null(range)) {
      lookup <- range
      measure(case, query, "range", 1L, direct, expected)
    }
  }
  if (expression_query && methods != "base") {
    for (nt in if (length(x) < 262144L) 1L else threads) {
      measure(case, query, if (query == "equal") "subset_then_covers" else "expression",
              nt, expr, expected)
      if (query == "equal") measure(case, query, "covers_then_subset", nt, reverse, expected)
    }
  }
}

layout <- Sys.getenv("MEMBERSHIP_LAYOUT")
code_sets <- list(adjacent = c(1L, 2L, 3L), holes = c(1L, 3L, 5L),
                  sparse = c(1L, 1000001L, 2000001L))
compare_disjoint <- function() {
  pattern <- rep_len(c(1L, 2L, 1L, 1L, 2L), n)
  for (name in names(code_sets)) {
    y <- code_sets[[name]]
    compare(paste0(name, "_no_hit"), y[pattern], y[3L], "disjoint")
  }
}
if (cases == "paired_ranges") {
  stopifnot(revised)
  revision <- getLoadedDLLs()[["hutilscpp"]]
  baseline <- dyn.load(Sys.getenv("MEMBERSHIP_PR66_DLL"), local = TRUE)
  kernels <- lapply(list(pr66 = baseline, revised = revision), function(dll) {
    getDLLRegisteredRoutines(dll)[[".Call"]][["Canys"]]
  })
  stopifnot(!is.null(kernels$pr66), !is.null(kernels$revised),
            !identical(kernels$pr66$address, kernels$revised$address))
  operands <- new.env(parent = baseenv())
  expr <- quote(x %in% y)
  call_kernel <- function(kernel) .Call(kernel, expr, operands, TRUE, FALSE, nt)
  for (k in c(26L, 4096L)) {
    operands$y <- seq_len(k)
    operands$x <- rep_len(operands$y, n)
    for (nt in threads) {
      stopifnot(identical(call_kernel(kernels$pr66), TRUE),
                identical(call_kernel(kernels$revised), TRUE))
      for (sample in seq_len(iterations)) {
        order <- if (sample %% 2L == 1L) names(kernels) else rev(names(kernels))
        for (build in order) {
          kernel <- kernels[[build]]
          seconds <- system.time(answer <- call_kernel(kernel), gcFirst = FALSE)[["elapsed"]]
          stopifnot(identical(answer, TRUE))
          results[[length(results) + 1L]] <- data.frame(
            build = build, case = paste0(k, "_complete"), query = "subset",
            method = "expression", threads = nt, median_s = seconds, alloc_bytes = NA_real_,
            largest_alloc_bytes = NA_real_, run = "paired_range", sample = sample,
            rows = n, timed_calls = 1L
          )
        }
      }
    }
    rm("x", envir = operands)
    invisible(gc())
  }
} else if (cases == "scale") {
  for (name in names(code_sets)) {
    y <- code_sets[[name]]
    case <- paste0(name, "_all")
    if (include(case, "subset") || (name == "sparse" && include("sparse_complete", "covers"))) {
      x <- rep_len(y[c(1L, 2L, 1L, 3L, 2L)], n)
      compare(case, x, y, "subset", expected = TRUE)
      if (name == "sparse") compare("sparse_complete", x, y, "covers", expected = TRUE)
      rm(x)
    }
    if (name == "sparse") {
      compare("sparse_missing", rep_len(y[c(1L, 2L, 1L, 1L, 2L)], n), y,
              "covers", expected = FALSE)
    }
    invisible(gc())
  }
  for (k in c(26L, 4096L)) {
    y <- seq_len(k)
    case <- paste0(k, "_complete")
    if (include(case, "subset") || include(case, if (k == 26L) "covers" else "equal")) {
      x <- rep_len(y, n)
      compare(case, x, y, "subset", expected = TRUE)
      if (k == 26L) compare(case, x, y, "covers", expected = TRUE)
      if (k == 4096L) compare(case, x, y, "equal", expected = TRUE)
      rm(x)
    }
    invisible(gc())
  }
  y <- seq_len(4096L)
  compare("4096_missing", rep_len(y[-length(y)], n), y, "equal", expected = FALSE)
  invisible(gc())
  case <- "4096_late_outside"
  if (include(case, "equal") || (revised && (include(case, "diagnose") || include(case, "counts")))) {
    x <- rep_len(y, n)
    x[n] <- 0L
    compare(case, x, y, "equal", expected = FALSE)
    if (revised) {
      expected <- list(n_outside = 1L, first_outside = n, missing = integer())
      compare(case, x, y, "diagnose", expected = expected)
      expected <- rep.int(n %/% length(y), length(y))
      extra <- n %% length(y)
      expected[seq_len(extra)] <- expected[seq_len(extra)] + 1L
      last <- (n - 1L) %% length(y) + 1L
      expected[last] <- expected[last] - 1L
      compare(case, x, y, "counts",
              expected = list(counts = expected, n_outside = 1L))
    }
    rm(x)
    invisible(gc())
  }
  if (methods != "base" && include("seq_len_fresh", "overlaps")) {
    measure("seq_len_fresh", "overlaps", "expression", 1L,
            function() anys(seq_len(n) %in% 1L, nThread = 1L), TRUE)
    invisible(gc())
  }
  if (revised && methods != "base" && include("seq_len_fresh", "first_in")) {
    measure("seq_len_fresh", "first_in", "direct", 1L,
            function() first_in(seq_len(n), 1L), 1L)
  }
  if (revised && methods != "base" && include("26_many_interleaved", "equal_by")) {
    groups <- 1024L
    y <- seq_len(26L)
    group <- rep_len(seq_len(groups), n)
    x <- rep_len(rep(y, each = groups), n)
    expected <- seq_len(groups) <= n - (length(y) - 1L) * groups
    measure("26_many_interleaved", "equal_by", "direct", 1L,
            function() setequal_by(x, group, y), expected)
  }
} else if (cases == "ranges") {
  for (k in c(26L, 4096L)) {
    y <- seq_len(k)
    compare(paste0(k, "_complete"), rep_len(y, n), y, "subset",
            if (revised) setrange(1, k) else NULL)
  }
} else if (cases == "disjoint") {
  compare_disjoint()
} else if (nzchar(layout)) {
  stopifnot(revised, layout %in% c("adaptive", "packed", "byte", "table"))
  y <- seq.int(1L, 51L, by = 2L)
  compare("26_with_holes", rep_len(y, n), y, "subset")
  if (layout != "table") {
    set.seed(66L)
    for (k in c(4096L, 65536L, 262144L, 1048576L)) {
      y <- seq_len(k)
      target <- setrange(1L, k)
      x <- rep_len(sample.int(k - 1L), n)
      case <- paste0(k, "_shuffled_missing")
      measure(case, "equal", "range", 1L, function() setequal_int(x, target), FALSE)
      measure(case, "covers", "range", 1L, function() setcovers(x, target), FALSE)
      for (nt in threads) {
        measure(case, "covers", "expression", nt, function() alls(y %in% x, nThread = nt), FALSE)
      }
    }
  }
} else {
  # Reuse exactly the same pattern of row indices for all three spacings.
  pattern <- rep_len(c(1L, 2L, 1L, 3L, 2L), n)
  missing_pattern <- rep_len(c(1L, 2L, 1L, 1L, 2L), n)
  for (name in names(code_sets)) {
    y <- code_sets[[name]]
    x <- y[pattern]
    compare(paste0(name, "_tiny"), x[1:12], y, "subset")
    compare(paste0(name, "_all"), x, y, "subset")
    compare(paste0(name, "_complete"), x, y, "covers")
    compare(paste0(name, "_early_hit"), x, y, "overlaps")
    compare(paste0(name, "_missing"), y[missing_pattern], y, "covers")
  }
  compare_disjoint()
  y <- seq.int(1L, 51L, by = 2L)
  compare("26_with_holes", rep_len(y, n), y, "subset")
  for (k in c(26L, 4096L)) {
    y <- seq_len(k)
    range <- if (revised) setrange(1, k) else NULL
    x <- rep_len(y, n)
    compare(paste0(k, "_complete"), x, y, "subset", range)
    compare(paste0(k, "_complete"), x, y, "equal", range)
    compare(paste0(k, "_missing"), rep_len(y[-k], n), y, "equal", range)
    x[n] <- 0L
    compare(paste0(k, "_late_outside"), x, y, "equal", range)
    compare(paste0(k, "_late_outside"), x, y, "diagnose", range)
    if (k == 4096L) compare("4096_late_outside", x, y, "counts", range)
    x[1L] <- 0L
    compare(paste0(k, "_early_outside"), x, y, "equal", range)
    compare(paste0(k, "_early_outside"), x, y, "subset", range)
  }
  x <- c(rep.int(0L, n - 1L), 1L)
  compare("late_hit", x, 1L, "overlaps")

  if (revised) {
    for (k in c(26L, 130L)) {
      y <- seq_len(k)
      groups <- 1024L
      group <- rep(seq_len(groups), k)
      x <- rep(y, each = groups)
      x[2L] <- 0L
      x <- c(x, 0L)
      group <- c(group, groups)
      for (query in c("covers_by", "equal_by")) {
        equal <- query == "equal_by"
        base <- function() {
          z <- split(x, match(group, unique(group)))
          unname(vapply(z, function(z) if (equal) base::setequal(z, y) else all(y %in% z), FALSE))
        }
        direct <- function() if (equal) setequal_by(x, group, y) else setcovers_by(x, group, y)
        expected <- base()
        case <- paste0(k, "_many_interleaved")
        measure(case, query, "base", 1L, base, expected)
        measure(case, query, "direct", 1L, direct, expected)
      }
    }
  }

  # Construct a new compact vector inside each fresh call, including the profiled
  # call. A separately warmed vector has resident data before the clock starts.
  warm <- rep_len(seq_len(2^22), 2^22)
  for (state in c("fresh", "warm")) {
    input <- if (state == "fresh") function() seq_len(2^22) else function() warm
    case <- paste0("seq_len_", state)
    measure(case, "first_in", "base", 1L, function() first_true(input() %in% 1L), 1L)
    measure(case, "overlaps", "expression", 1L, function() anys(input() %in% 1L, nThread = 1L), TRUE)
    if (revised) {
      measure(case, "first_in", "direct", 1L, function() first_in(input(), 1L), 1L)
    }
  }
}

out <- do.call(rbind, results)
if (revised && !nzchar(layout) && (!nzchar(cases) || cases == "scale")) {
  first <- out$case == "seq_len_fresh" & out$method != "base"
  first_length <- if (cases == "scale") n else 2^22
  stopifnot(all(out$largest_alloc_bytes[first] < 4 * first_length))
}
if (nzchar(layout)) out$build <- layout
write.csv(out, args[2L], row.names = FALSE)
print(out, row.names = FALSE, digits = 4L)
