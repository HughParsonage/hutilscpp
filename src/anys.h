#ifndef HUTILSCPP_ANYS_H
#define HUTILSCPP_ANYS_H

// Internal to Canys.c and Canys_in.c: anys() / alls().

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

// any(x %in% table) / all(x %in% table), or NULL when unsupported
SEXP any_all_in(SEXP x, SEXP table, bool all, int nThread);

#endif
