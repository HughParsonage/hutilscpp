#ifndef HUTILSCPP_ANYS_H
#define HUTILSCPP_ANYS_H

// Internal to anys(), alls(), and the integer membership routines.

#include "hutilscpp.h"
#include <string.h>

// Elements per block. A scan checks whether it can stop once per block, so a
// deciding element is noticed within a few hundred nanoseconds, and block
// loops have a trip count that is a multiple of every vector width.
#define AA_BLOCK 1024

// Threads are used only past AA_PAR_MIN_N elements. The first AA_PAR_PREFIX
// elements are scanned serially first so an early answer never pays for team
// startup; the remainder is handed out in chunks of AA_PAR_CHUNK.
#define AA_PAR_MIN_N 262144
#define AA_PAR_PREFIX 65536
#define AA_PAR_CHUNK 65536

// What a scan of [lo, hi) reports. AA_HIT: the answer is settled, so no more
// elements need be read. AA_NA: a missing value was seen.
#define AA_HIT 1
#define AA_NA 2

typedef int (*aa_scan_fn)(void * ctx, R_xlen_t lo, R_xlen_t hi);

typedef struct {
  SEXP value;
  const char * label; // Public argument or expression operand
} aa_operand;

// Scan [0, N) with scan(ctx, ., .), in parallel chunks when worthwhile,
// stopping once any chunk reports AA_HIT. Returns the OR of the flags.
int aa_drive(aa_scan_fn scan, void * ctx, R_xlen_t N, int nThread);

// Flags of a scan of x (unclassed integer, logical, or double) comparing each
// element with scalars: op is OP_EQ / OP_NE against a (ad for double x), or
// OP_BW / OP_WB, inside / outside [a, b] ([ad, ad2] for double x).
int aa_scalar_flags(SEXP x, int op, int a, int b, double ad, double ad2, int nThread);

static inline bool aa_int_like(SEXP x) {
  return TYPEOF(x) == INTSXP || TYPEOF(x) == LGLSXP;
}

// logical vectors share integer storage, with NA_LOGICAL == NA_INTEGER
static inline const int * aa_ints(SEXP x) {
  return TYPEOF(x) == LGLSXP ? LOGICAL(x) : INTEGER(x);
}

static inline const int * aa_int_ptr(SEXP x) {
#if R_VERSION >= R_Version(3, 5, 0)
  return DATAPTR_OR_NULL(x);
#else
  return aa_ints(x);
#endif
}

// # nocov start
static inline void aa_workspace_error(const char * label, uint64_t n, size_t size) {
  const uint64_t limit = SIZE_MAX < (uint64_t)R_XLEN_T_MAX ? SIZE_MAX : (uint64_t)R_XLEN_T_MAX;
  error("%s required %llu workspace entries of %zu bytes, but the limit is %llu entries of that size.",
        label, (unsigned long long)n, size, (unsigned long long)(limit / size));
}
// # nocov end

// Used on the main thread when the input has no resident data pointer.
static inline R_xlen_t aa_int_region(SEXP x, R_xlen_t at, R_xlen_t n, int * buf, const char * label) {
#if R_VERSION >= R_Version(3, 5, 0)
  R_xlen_t got = TYPEOF(x) == LGLSXP ? LOGICAL_GET_REGION(x, at, n, buf) :
    INTEGER_GET_REGION(x, at, n, buf);
  if (got <= 0 || got > n) {
    error("%s returned a region of length %lld at position %lld, but the region must have length from 1 through %lld.",
          label, (long long)got, (long long)at + 1, (long long)n);
  }
  return got;
#else
  // Older R versions always provide resident data through aa_int_ptr().
  error("%s was read by region, but this R version requires resident integer or logical data.", label); // # nocov
  return 0;
#endif
}

bool aa_integer_relation(aa_operand x, aa_operand y, bool all, int nThread);

// any(x %in% table) / all(x %in% table), or NULL when unsupported
SEXP any_all_in(SEXP x, SEXP table, bool all, bool negate, int nThread);

#endif
