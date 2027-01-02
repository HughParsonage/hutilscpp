#include <R.h>
#include <Rinternals.h>
#include <R_ext/Altrep.h>

static R_altrep_class_t integer_class;
static R_altrep_class_t logical_class;

static R_xlen_t fixture_length(SEXP x) {
  return (R_xlen_t)REAL_ELT(R_altrep_data1(x), 0);
}

static int fixture_limit(SEXP x) {
  return INTEGER_ELT(R_altrep_data2(x), 0);
}

static int fixture_integer(SEXP x, R_xlen_t i) {
  if (fixture_limit(x)) return (int)(i % 7) + 1;
  return i == fixture_length(x) - 1 ? 8 : 7;
}

static int fixture_logical(SEXP x, R_xlen_t i) {
  const int value = (int)(i % 3);
  return value == 2 ? NA_LOGICAL : value;
}

static R_xlen_t fixture_region_size(SEXP x, R_xlen_t start, R_xlen_t n) {
  const int limit = fixture_limit(x);
  const R_xlen_t available = fixture_length(x) - start;
  if (n > available) n = available;
  return limit > 0 && n > limit ? limit : n;
}

static R_xlen_t fixture_integer_region(SEXP x, R_xlen_t start, R_xlen_t n, int * out) {
  const int limit = fixture_limit(x);
  if (limit < 0) {
    // Make a malformed region provider without writing past the buffer.
    return limit == -1 ? 0 : n + 1;
  }
  n = fixture_region_size(x, start, n);
  if (limit == 0) {
    for (R_xlen_t i = 0; i < n; ++i) out[i] = 7;
    if (n && start + n == fixture_length(x)) out[n - 1] = 8;
  } else {
    for (R_xlen_t i = 0; i < n; ++i) out[i] = (int)((start + i) % 7) + 1;
  }
  return n;
}

static R_xlen_t fixture_logical_region(SEXP x, R_xlen_t start, R_xlen_t n, int * out) {
  n = fixture_region_size(x, start, n);
  for (R_xlen_t i = 0; i < n; ++i) out[i] = fixture_logical(x, start + i);
  return n;
}

SEXP membership_fixture(SEXP n, SEXP limit, SEXP logical) {
  return R_new_altrep(asLogical(logical) ? logical_class : integer_class, n, limit);
}

void R_init_membership_altrep(DllInfo * dll) {
  integer_class = R_make_altinteger_class("integer_fixture", "membership_altrep", dll);
  logical_class = R_make_altlogical_class("logical_fixture", "membership_altrep", dll);
  R_set_altrep_Length_method(integer_class, fixture_length);
  R_set_altrep_Length_method(logical_class, fixture_length);
  R_set_altinteger_Elt_method(integer_class, fixture_integer);
  R_set_altlogical_Elt_method(logical_class, fixture_logical);
  R_set_altinteger_Get_region_method(integer_class, fixture_integer_region);
  R_set_altlogical_Get_region_method(logical_class, fixture_logical_region);
}
