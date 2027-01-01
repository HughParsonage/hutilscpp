#include "anys.h"

// any(x <op> y) and all(x <op> y) without materialising the logical vector.
//
// This file parses the call, evaluates the operands, and holds the kernel for
// the comparison operators and %between%; %in% is in Canys_in.c.
//
// For a comparison, any() and all() are one search. For any() we look for an
// element where the comparison is TRUE; for all() we look for one where it is
// FALSE, and since !(x op y) == (x inv_op(op) y) whenever both operands are
// present, all() is the same search with the operator inverted.  Alongside the
// search we record whether any operand pair had a missing value, so that the
// result is NA exactly when base R's would be:
//
//   any: TRUE if a TRUE was found, else NA if an NA was seen (and !na.rm), else FALSE
//   all: FALSE if a FALSE was found, else NA if an NA was seen (and !na.rm), else TRUE
//
// Speed comes from scanning fixed-size blocks branch-free: the inner loop has
// a compile-time trip count and no early exit, so compilers vectorise it even
// at -O2, and the hit test happens once per block.  Long vectors can be split
// across threads, which stop at the next chunk once any thread finds a hit.

#if defined(_OPENMP) && _OPENMP >= 201307
#define AA_SIMD _Pragma("omp simd reduction(+:hit, na)")
#else
#define AA_SIMD
#endif

// (double)NA_INTEGER: every other int converts to a larger double
#define AA_NA_INT_DBL -2147483648.0

enum {
  AA_XI_AI, // integer x, integer scalar(s)
  AA_XD_AD, // double x, double scalar(s)
  AA_XI_YI, // integer x, integer vector
  AA_XD_YD, // double x, double vector
  AA_XD_YI  // double x, integer vector
};

typedef struct {
  int kind;
  int op;
  const int * xi;
  const double * xd;
  const int * yi;
  const double * yd;
  // the scalar, or for OP_BW / OP_WB the bounds [ai, ai2] or [ad, ad2]
  int ai;
  int ai2;
  double ad;
  double ad2;
} aa_ctx;

// Scan [lo, hi). NAK is true when the operands at k include a missing value.
// HITK is the comparison at k, and must already be false whenever NAK is true,
// so that a block can never mistake a missing value for a hit.
//
// The accumulators count hits and missing values. Counting (rather than OR-ing)
// is the pattern compilers vectorise best: compare, then subtract the lane
// mask. ACC is as wide as the elements compared, so nothing is narrowed or
// widened inside the block, and a block is too short for a count to overflow.
#define AA_SCAN(ACC, NAK, HITK)                                        \
  {                                                                    \
    R_xlen_t i = lo;                                                   \
    for (; i + AA_BLOCK <= hi; i += AA_BLOCK) {                        \
      ACC hit = 0, na = 0;                                             \
      AA_SIMD                                                          \
      for (int j = 0; j < AA_BLOCK; ++j) {                             \
        const R_xlen_t k = i + j;                                      \
        hit += (ACC)(HITK);                                            \
        na += (ACC)(NAK);                                              \
      }                                                                \
      flags |= na ? AA_NA : 0;                                         \
      if (hit) {                                                       \
        return flags | AA_HIT;                                         \
      }                                                                \
    }                                                                  \
    ACC hit = 0, na = 0;                                               \
    for (R_xlen_t k = i; k < hi; ++k) {                                \
      hit += (ACC)(HITK);                                              \
      na += (ACC)(NAK);                                                \
    }                                                                  \
    flags |= na ? AA_NA : 0;                                           \
    return hit ? (flags | AA_HIT) : flags;                             \
  }

// One scan per operator. PRESENT is true when the operands at k are both
// present, and is folded into every comparison that could otherwise hold for
// a missing value. For doubles PRESENT is 1: IEEE comparisons involving NaN
// are false, except !=, which is written as (l < r) | (l > r) for that reason.
// OP_TRUE / OP_FALSE: the comparison holds for every / no present element,
// as when an integer x is compared with a double that no integer can reach.
#define AA_OPS(ACC, NAK, PRESENT, L, R)                                \
  switch (op) {                                                        \
  case OP_NE: AA_SCAN(ACC, NAK, (((L) < (R)) | ((L) > (R))) & (PRESENT)) \
  case OP_EQ: AA_SCAN(ACC, NAK, ((L) == (R)) & (PRESENT))              \
  case OP_GE: AA_SCAN(ACC, NAK, ((L) >= (R)) & (PRESENT))              \
  case OP_LE: AA_SCAN(ACC, NAK, ((L) <= (R)) & (PRESENT))              \
  case OP_GT: AA_SCAN(ACC, NAK, ((L) >  (R)) & (PRESENT))              \
  case OP_LT: AA_SCAN(ACC, NAK, ((L) <  (R)) & (PRESENT))              \
  case OP_TRUE: AA_SCAN(ACC, NAK, !(NAK))                              \
  case OP_FALSE: AA_SCAN(ACC, NAK, 0)                                  \
  }

// OP_BW: A <= L <= B. OP_WB, its inverse: L < A or L > B.
#define AA_BETWEEN_OPS(ACC, NAK, PRESENT, L, A, B)                     \
  if (op == OP_BW) AA_SCAN(ACC, NAK, ((L) >= (A)) & ((L) <= (B)) & (PRESENT)) \
  if (op == OP_WB) AA_SCAN(ACC, NAK, (((L) < (A)) | ((L) > (B))) & (PRESENT))

static int aa_scan_cmp(void * vc, R_xlen_t lo, R_xlen_t hi) {
  const aa_ctx * c = vc;
  const int op = c->op;
  int flags = 0;
  switch (c->kind) {
  case AA_XI_AI: {
    // a and b are never NA_INTEGER
    const int * x = c->xi;
    const int a = c->ai, b = c->ai2;
    AA_BETWEEN_OPS(uint32_t, x[k] == NA_INTEGER, x[k] != NA_INTEGER, x[k], a, b)
    AA_OPS(uint32_t, x[k] == NA_INTEGER, x[k] != NA_INTEGER, x[k], a)
  }
    break;
  case AA_XD_AD: {
    // a and b are never NaN
    const double * x = c->xd;
    const double a = c->ad, b = c->ad2;
    AA_BETWEEN_OPS(uint64_t, ISNAN(x[k]), 1, x[k], a, b)
    AA_OPS(uint64_t, ISNAN(x[k]), 1, x[k], a)
  }
    break;
  case AA_XI_YI: {
    const int * x = c->xi;
    const int * y = c->yi;
    AA_OPS(uint32_t,
           (x[k] == NA_INTEGER) | (y[k] == NA_INTEGER),
           (x[k] != NA_INTEGER) & (y[k] != NA_INTEGER),
           x[k], y[k])
  }
    break;
  case AA_XD_YD: {
    const double * x = c->xd;
    const double * y = c->yd;
    AA_OPS(uint64_t, ISNAN(x[k]) | ISNAN(y[k]), 1, x[k], y[k])
  }
    break;
  case AA_XD_YI: {
    const double * x = c->xd;
    const int * y = c->yi;
    AA_OPS(uint64_t,
           ISNAN(x[k]) | ((double)y[k] == AA_NA_INT_DBL),
           (double)y[k] != AA_NA_INT_DBL,
           x[k], (double)y[k])
  }
    break;
  }
  return flags; // # nocov
}

int aa_drive(aa_scan_fn scan, void * ctx, R_xlen_t N, int nThread) {
#ifdef _OPENMP
  if (nThread > 1 && N >= AA_PAR_MIN_N) {
    int flags = scan(ctx, 0, AA_PAR_PREFIX);
    if (flags & AA_HIT) {
      return flags;
    }
    const R_xlen_t rest = N - AA_PAR_PREFIX;
    const R_xlen_t nchunks = (rest + AA_PAR_CHUNK - 1) / AA_PAR_CHUNK;
    if (nThread > nchunks) {
      nThread = (int)nchunks;
    }
    int stop = 0;
    int pflags = 0;
#pragma omp parallel for num_threads(nThread) schedule(dynamic) reduction(|:pflags)
    for (R_xlen_t ch = 0; ch < nchunks; ++ch) {
      int s;
#pragma omp atomic read
      s = stop;
      if (s) {
        continue;
      }
      const R_xlen_t lo = AA_PAR_PREFIX + ch * AA_PAR_CHUNK;
      const R_xlen_t hi = (N - lo > AA_PAR_CHUNK) ? lo + AA_PAR_CHUNK : N;
      const int f = scan(ctx, lo, hi);
      if (f & AA_HIT) {
#pragma omp atomic write
        stop = 1;
      }
      pflags |= f;
    }
    return flags | pflags;
  }
#else
  (void)nThread;
#endif
  return scan(ctx, 0, N);
}

int aa_scalar_flags(SEXP x, int op, int a, int b, double ad, double ad2, int nThread) {
  aa_ctx c = {0};
  c.op = op;
  if (TYPEOF(x) == REALSXP) {
    c.kind = AA_XD_AD;
    c.xd = REAL(x);
    c.ad = ad;
    c.ad2 = ad2;
  } else {
    c.kind = AA_XI_AI;
    c.xi = aa_ints(x);
    c.ai = a;
    c.ai2 = b;
  }
  return aa_drive(aa_scan_cmp, &c, xlength(x), nThread);
}

static SEXP aa_result(int flags, bool all, bool na_rm) {
  if (flags & AA_HIT) {
    return ScalarLogical(all ? FALSE : TRUE);
  }
  if ((flags & AA_NA) && !na_rm) {
    return ScalarLogical(NA_LOGICAL);
  }
  return ScalarLogical(all ? TRUE : FALSE);
}

// For integer x (present values lie in [-INT_MAX, INT_MAX]) and a present
// double a, rewrite `x op a` as `x op' *ai` with an integer threshold, or as
// OP_TRUE / OP_FALSE when the answer is the same for every present x. This
// keeps the scan on 32-bit lanes instead of converting each x to double.
static int int_threshold(int op, double a, int * ai) {
  const double lo = -INT_MAX, hi = INT_MAX;
  switch (op) {
  case OP_EQ:
  case OP_NE:
    if (a >= lo && a <= hi && floor(a) == a) {
      *ai = (int)a;
      return op;
    }
    return op == OP_EQ ? OP_FALSE : OP_TRUE;
  case OP_GT: { // x > a  <=>  x > floor(a)
    const double f = floor(a);
    if (f >= hi) return OP_FALSE;
    if (f < lo) return OP_TRUE;
    *ai = (int)f;
    return OP_GT;
  }
  case OP_LE: { // x <= a  <=>  x <= floor(a)
    const double f = floor(a);
    if (f >= hi) return OP_TRUE;
    if (f < lo) return OP_FALSE;
    *ai = (int)f;
    return OP_LE;
  }
  case OP_GE: { // x >= a  <=>  x >= ceil(a)
    const double c = ceil(a);
    if (c > hi) return OP_FALSE;
    if (c <= lo) return OP_TRUE;
    *ai = (int)c;
    return OP_GE;
  }
  case OP_LT: { // x < a  <=>  x < ceil(a)
    const double c = ceil(a);
    if (c > hi) return OP_TRUE;
    if (c <= lo) return OP_FALSE;
    *ai = (int)c;
    return OP_LT;
  }
  }
  return 0; // # nocov
}

static inline bool aa_has_dim(SEXP x) {
  return !isNull(getAttrib(x, R_DimSymbol));
}

// any(x op y) / all(x op y) as TRUE / FALSE / NA, or NULL when the operands
// are outside what the kernel reproduces exactly (other types, classed
// objects, recycling, non-conformable arrays).
static SEXP any_all_xy(SEXP x, int op, SEXP y, bool all, bool na_rm, int nThread) {
  if ((TYPEOF(x) != REALSXP && !aa_int_like(x)) ||
      (TYPEOF(y) != REALSXP && !aa_int_like(y)) ||
      isObject(x) || isObject(y)) {
    return R_NilValue;
  }
  R_xlen_t N = xlength(x);
  R_xlen_t Ny = xlength(y);
  const bool xdim = aa_has_dim(x), ydim = aa_has_dim(y);
  if (xdim && ydim &&
      !R_compute_identical(getAttrib(x, R_DimSymbol), getAttrib(y, R_DimSymbol), 0)) {
    return R_NilValue; // non-conformable arrays
  }
  if ((xdim && Ny > N) || (ydim && N > Ny)) {
    return R_NilValue; // dims do not match the length of the other operand
  }

  const int otherwise = all ? TRUE : FALSE;
  if (N == 0 || Ny == 0) {
    return ScalarLogical(otherwise);
  }
  if (N == 1 && Ny > 1) {
    // a <op> y  ==  y <rev op> a
    SEXP tmp = x;
    x = y;
    y = tmp;
    R_xlen_t ntmp = N;
    N = Ny;
    Ny = ntmp;
    op = rev_op(op);
  }
  if (Ny != 1 && Ny != N) {
    return R_NilValue; // recycling, possibly with a warning
  }
  if (all) {
    op = inv_op(op);
  }

  aa_ctx c = {0};
  c.op = op;
  if (Ny == 1) {
    const bool a_na = aa_int_like(y) ? (aa_ints(y)[0] == NA_INTEGER) : ISNAN(REAL(y)[0]);
    if (a_na) {
      return ScalarLogical(na_rm ? otherwise : NA_LOGICAL);
    }
    if (TYPEOF(x) == REALSXP) {
      c.kind = AA_XD_AD;
      c.xd = REAL(x);
      c.ad = aa_int_like(y) ? (double)aa_ints(y)[0] : REAL(y)[0];
    } else {
      c.kind = AA_XI_AI;
      c.xi = aa_ints(x);
      if (aa_int_like(y)) {
        c.ai = aa_ints(y)[0];
      } else {
        c.op = int_threshold(op, REAL(y)[0], &c.ai);
      }
    }
    if (c.op == OP_FALSE && na_rm) {
      return ScalarLogical(otherwise);
    }
  } else {
    if (aa_int_like(x) && TYPEOF(y) == REALSXP) {
      // put the double operand first
      SEXP tmp = x;
      x = y;
      y = tmp;
      c.op = rev_op(op);
    }
    if (TYPEOF(x) == REALSXP) {
      c.xd = REAL(x);
      if (TYPEOF(y) == REALSXP) {
        c.kind = AA_XD_YD;
        c.yd = REAL(y);
      } else {
        c.kind = AA_XD_YI;
        c.yi = aa_ints(y);
      }
    } else {
      c.kind = AA_XI_YI;
      c.xi = aa_ints(x);
      c.yi = aa_ints(y);
    }
  }
  return aa_result(aa_drive(aa_scan_cmp, &c, N, nThread), all, na_rm);
}

// For integer x, the integer bounds [*a, *b] equivalent to lo <= x <= hi
// (NaN meaning unbounded). Returns false when no integer lies in between.
static bool int_bounds(double lo, double hi, int * a, int * b) {
  lo = ISNAN(lo) ? -INT_MAX : ceil(lo);
  hi = ISNAN(hi) ? INT_MAX : floor(hi);
  if (lo < -INT_MAX) {
    lo = -INT_MAX;
  }
  if (hi > INT_MAX) {
    hi = INT_MAX;
  }
  if (lo > hi) {
    return false;
  }
  *a = (int)lo;
  *b = (int)hi;
  return true;
}

// any / all of data.table's x %between% y for a numeric y of length 2:
// lower <= x <= upper, where a missing bound is no bound, and missing x is NA.
// NULL for anything else (vector bounds, logical x, classed objects).
static SEXP any_all_between(SEXP x, SEXP y, bool all, bool na_rm, int nThread) {
  if ((TYPEOF(x) != INTSXP && TYPEOF(x) != REALSXP) || isObject(x) ||
      (TYPEOF(y) != REALSXP && !aa_int_like(y)) || isObject(y) ||
      xlength(y) != 2) {
    return R_NilValue;
  }
  const R_xlen_t N = xlength(x);
  if (N == 0) {
    return ScalarLogical(all ? TRUE : FALSE);
  }
  double lo, hi;
  if (aa_int_like(y)) {
    const int * yp = aa_ints(y);
    lo = yp[0] == NA_INTEGER ? R_NaN : yp[0];
    hi = yp[1] == NA_INTEGER ? R_NaN : yp[1];
  } else {
    lo = REAL(y)[0];
    hi = REAL(y)[1];
  }
  aa_ctx c = {0};
  c.op = all ? OP_WB : OP_BW;
  if (TYPEOF(x) == REALSXP) {
    c.kind = AA_XD_AD;
    c.xd = REAL(x);
    c.ad = ISNAN(lo) ? R_NegInf : lo;
    c.ad2 = ISNAN(hi) ? R_PosInf : hi;
  } else {
    c.kind = AA_XI_AI;
    c.xi = INTEGER(x);
    if (!int_bounds(lo, hi, &c.ai, &c.ai2)) {
      c.op = all ? OP_TRUE : OP_FALSE;
    }
  }
  if (c.op == OP_FALSE && na_rm) {
    return ScalarLogical(FALSE);
  }
  return aa_result(aa_drive(aa_scan_cmp, &c, N, nThread), all, na_rm);
}

// The operator named by f, matched exactly (do_op2M matches prefixes, so it
// would read `<-` as <=), or 0.
static int aa_op(SEXP f) {
  if (TYPEOF(f) != SYMSXP) {
    return 0;
  }
  const char * s = CHAR(PRINTNAME(f));
  if (s[0] == '\0') {
    return 0; // # nocov
  }
  if (s[0] == '%') {
    if (strcmp(s, "%in%") == 0) return OP_IN;
    if (strcmp(s, "%between%") == 0) return OP_BW;
    if (strcmp(s, "%notin%") == 0) return OP_NI;
    return 0;
  }
  if (s[1] == '\0') {
    return s[0] == '>' ? OP_GT : (s[0] == '<' ? OP_LT : 0);
  }
  if (s[1] != '=' || s[2] != '\0') {
    return 0;
  }
  switch (s[0]) {
  case '!': return OP_NE;
  case '=': return OP_EQ;
  case '>': return OP_GE;
  case '<': return OP_LE;
  }
  return 0;
}

// The functions each operator may be for the C path to stand in for it:
// element op - 1 is a list of them (base's comparisons and %in%; data.table's
// %between%; base's or data.table's %notin%). Set by Canys_init() from .onLoad.
static SEXP aa_refs = NULL;

SEXP Canys_init(SEXP refs) {
  if (TYPEOF(refs) != VECSXP || xlength(refs) != OP_NI) {
    error("Internal error(Canys_init): expected a list of length %d.", OP_NI); // # nocov
  }
  if (aa_refs != NULL) {
    R_ReleaseObject(aa_refs); // # nocov
  }
  R_PreserveObject(refs);
  aa_refs = refs;
  return R_NilValue;
}

static bool aa_is_ref(int op, SEXP f) {
  SEXP ok = VECTOR_ELT(aa_refs, op - 1);
  if (TYPEOF(ok) != VECSXP) {
    return false; // # nocov
  }
  for (R_xlen_t i = 0; i < xlength(ok); ++i) {
    if (VECTOR_ELT(ok, i) == f) {
      return true;
    }
  }
  return false;
}

// sexpr is the unevaluated `x <op> y`. Parsing it and evaluating the operands
// here, rather than in R, removes most of the fixed cost of a call.
//
// Returns
//   TRUE / FALSE / NA   the answer;
//   NULL                sexpr is not `x <op> y` for an operator handled here
//                       (or that operator has been masked), or env is not an
//                       environment: nothing has been evaluated;
//   list(x, y)          the evaluated operands, which the kernels do not
//                       handle, for the caller to compare in R.
SEXP Canys(SEXP sexpr, SEXP env, SEXP All, SEXP NaRm, SEXP nthreads) {
  if (TYPEOF(NaRm) != LGLSXP || xlength(NaRm) != 1 || LOGICAL(NaRm)[0] == NA_LOGICAL) {
    error("`na.rm` must be TRUE or FALSE.");
  }
  const bool all = asLogical(All) == TRUE;
  const bool na_rm = LOGICAL(NaRm)[0];
  int nThread = asInteger(nthreads);
  if (nThread == NA_INTEGER || nThread < 1) {
    nThread = 1; // # nocov
  }
  if (TYPEOF(sexpr) != LANGSXP || length(sexpr) != 3 || !isEnvironment(env) ||
      aa_refs == NULL) {
    return R_NilValue;
  }
  const int op = aa_op(CAR(sexpr));
  if (op == 0) {
    return R_NilValue;
  }
  if (op == OP_BW) {
    // %between% reads `x %between% .(lo, hi)` from its unevaluated RHS
    static SEXP dot_sym = NULL;
    if (dot_sym == NULL) {
      dot_sym = install(".");
    }
    SEXP rhs = CADDR(sexpr);
    if (TYPEOF(rhs) == LANGSXP && CAR(rhs) == dot_sym) {
      return R_NilValue;
    }
  }
  // Evaluated in the order R would: the function, then x, then y.
  if (!aa_is_ref(op, findFun(CAR(sexpr), env))) {
    return R_NilValue;
  }
  SEXP x = PROTECT(eval(CADR(sexpr), env));
  SEXP y = PROTECT(eval(CADDR(sexpr), env));
  SEXP ans;
  switch (op) {
  case OP_IN:
    ans = any_all_in(x, y, all, nThread);
    break;
  case OP_NI:
    // any(x %notin% t) == !all(x %in% t); all(x %notin% t) == !any(x %in% t)
    ans = any_all_in(x, y, !all, nThread);
    if (!isNull(ans)) {
      ans = ScalarLogical(!LOGICAL(ans)[0]);
    }
    break;
  case OP_BW:
    ans = any_all_between(x, y, all, na_rm, nThread);
    break;
  default:
    ans = any_all_xy(x, op, y, all, na_rm, nThread);
  }
  if (isNull(ans)) {
    ans = allocVector(VECSXP, 2);
    SET_VECTOR_ELT(ans, 0, x);
    SET_VECTOR_ELT(ans, 1, y);
  }
  UNPROTECT(2);
  return ans;
}
