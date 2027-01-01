# nocov start
.onLoad <- function(libname, pkgname) {
  if (is.null(getOption("hutilscpp.nThread"))) {
    options("hutilscpp.nThread" = 1L)
  }
  if (is.double(nThread <- getOption("hutilscpp.nThread"))) {
    options("hutilscpp.nThread" = as.integer(nThread))
  }
  # anys() / alls() evaluate in C only when the operator is one of these
  # functions: element op2M(operator) lists those it may be.
  .Call("Canys_init",
        list(list(base::`!=`), list(base::`==`), list(base::`>=`), list(base::`<=`),
             list(base::`>`), list(base::`<`),
             list(base::`%in%`),
             list(data.table::`%between%`),
             list(), list(),
             # base has %notin% from R 4.6.0, data.table only in recent versions
             list(get0("%notin%", baseenv(), mode = "function"),
                  get0("%notin%", asNamespace("data.table"), mode = "function",
                       inherits = FALSE))),
        PACKAGE = packageName)

  invisible(NULL)
}

.onUnload <- function(libpath) {
  library.dynam.unload("hutilscpp", libpath)
}
# nocov end

