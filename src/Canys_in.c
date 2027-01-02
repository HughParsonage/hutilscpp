#include "anys.h"

// any(x %in% table) and all(x %in% table) without materialising match().
//
// match() compares as double if either side is double (integer NA becoming
// NA_real_), otherwise as integer. NA matches NA and NaN matches NaN, but NA
// never matches NaN, and -0 matches 0. The result is never NA.
//
// A set is built from one side and the other side is scanned:
//
//   any:  set from the smaller side; stop at the first element in the set.
//         (Whether the two share a value reads the same from either side.)
//   all, table no longer than x:  set from table; scan x, stop at the first
//         element not in the set.
//   all, x shorter:  set from x, recording which members have been seen;
//         scan table, stop once every distinct x has been seen. This is the
//         case of checking that a few values all occur in a long vector,
//         which is often settled within the first few thousand elements.
//
// The set is a table indexed by value when its members are integers in a
// compact range (years, codes), otherwise a hash. Each member has a state:
// 0 not a member, 1 member not yet seen, 2 member seen.

typedef struct {
  bool all_int;          // present members are all integers (as values)
  bool direct;           // present members are integers in [lo, lo + span)
  bool contiguous;       // ... and every integer in that range is a member
  int lo;
  uint64_t span;
  double lo_d;           // lo and the last integer in range, as doubles
  double hi_d;
  unsigned char * state; // direct: state of lo + u at state[u]
  uint64_t * keys;       // hash: canonical keys, open addressing
  unsigned char * hstate;
  uint64_t mask;
  int shift;
  unsigned char na;      // state of NA (both NA_integer_ and NA_real_)
  unsigned char nan;     // state of NaN
  unsigned char zero;    // state of every non-member: 0, never written
  R_xlen_t n_present;    // distinct members other than NA and NaN
  double first;          // a member other than NA and NaN
  R_xlen_t need;         // distinct members
  R_xlen_t found;        // distinct members seen
  const char * label;
} aa_set;

static inline uint64_t aa_dbits(double v) {
  uint64_t u;
  memcpy(&u, &v, sizeof u);
  return u;
}

// For a NaN v: is it R's NA? (as R_IsNA: the low word of NA_real_ is 1954)
static inline bool aa_isNA(double v) {
  return (uint32_t)aa_dbits(v) == 1954;
}

// Keys of present values: -0 is keyed as 0
static inline uint64_t aa_dkey(double v) {
  return aa_dbits(v == 0 ? 0.0 : v);
}

static inline uint64_t aa_hash(const aa_set * s, uint64_t key) {
  return (key * 0x9E3779B97F4A7C15ULL) >> s->shift;
}

static inline unsigned char aa_load(const unsigned char * p) {
  unsigned char v;
#ifdef _OPENMP
#pragma omp atomic read
#endif
  v = *p;
  return v;
}

static inline unsigned char * aa_hfind(aa_set * s, uint64_t key) {
  uint64_t h = aa_hash(s, key);
  // A seen scan can claim this slot while another worker probes it.
  while (aa_load(s->hstate + h)) {
    if (s->keys[h] == key) {
      return s->hstate + h;
    }
    h = (h + 1) & s->mask;
  }
  return &s->zero;
}

static void aa_hinit(aa_set * s, int bits) {
  const uint64_t m = (uint64_t)1 << bits;
  if (m > SIZE_MAX / sizeof(uint64_t) || m > R_XLEN_T_MAX / sizeof(uint64_t)) {
    aa_workspace_error(s->label, m, sizeof(uint64_t)); // # nocov
  }
  s->mask = m - 1;
  s->shift = 64 - bits;
  s->keys = (uint64_t *)R_alloc(m, sizeof(uint64_t));
  s->hstate = (unsigned char *)R_alloc(m, sizeof(unsigned char));
  memset(s->hstate, 0, m);
}

static void aa_hput(aa_set * s, uint64_t key) {
  uint64_t h = aa_hash(s, key);
  while (s->hstate[h]) {
    h = (h + 1) & s->mask;
  }
  s->keys[h] = key;
  s->hstate[h] = 1;
}

// The table starts small and doubles to keep the load factor at most 2/3, so
// its size follows the number of distinct values, not the length of the side.
// (Outgrown tables are released with the rest of R_alloc's memory.)
static void aa_hadd(aa_set * s, uint64_t key) {
  uint64_t h = aa_hash(s, key);
  while (s->hstate[h]) {
    if (s->keys[h] == key) {
      return;
    }
    h = (h + 1) & s->mask;
  }
  if (3 * (uint64_t)(s->n_present + 1) > 2 * (s->mask + 1)) {
    const uint64_t * old_keys = s->keys;
    const unsigned char * old_state = s->hstate;
    const uint64_t old_m = s->mask + 1;
    aa_hinit(s, 64 - s->shift + 1);
    for (uint64_t i = 0; i < old_m; ++i) {
      if (old_state[i]) {
        aa_hput(s, old_keys[i]);
      }
    }
    aa_hput(s, key);
  } else {
    s->keys[h] = key;
    s->hstate[h] = 1;
  }
  s->n_present++;
}

// Lookups return the state of an element's value, for reading and (in a
// seen-tracking scan) writing. One per kind of set and type of element.

static inline unsigned char * aa_missing(aa_set * s, double v) {
  return aa_isNA(v) ? &s->na : &s->nan;
}

static inline unsigned char * look_i_direct(aa_set * s, int v) {
  // NA_INTEGER - lo never lands in range: members are at most INT_MAX
  const uint32_t u = (uint32_t)v - (uint32_t)s->lo;
  if (u < s->span) {
    return s->state + u;
  }
  return v == NA_INTEGER ? &s->na : &s->zero;
}

static inline unsigned char * look_d_direct(aa_set * s, double v) {
  if (v >= s->lo_d && v <= s->hi_d) {
    const int iv = (int)v;
    return (double)iv == v ? s->state + ((uint32_t)iv - (uint32_t)s->lo) : &s->zero;
  }
  return ISNAN(v) ? aa_missing(s, v) : &s->zero;
}

static inline unsigned char * look_i_hash_d(aa_set * s, int v) {
  return v == NA_INTEGER ? &s->na : aa_hfind(s, aa_dkey((double)v));
}

static inline unsigned char * look_d_hash(aa_set * s, double v) {
  return ISNAN(v) ? aa_missing(s, v) : aa_hfind(s, aa_dkey(v));
}

// The mixed/real path compares as doubles. Integer inputs without a data
// pointer are read in bounded regions without materialising them.
#define AA_NUM_REGION 4096
#define AA_NUM_WINDOW 16777216

typedef struct {
  SEXP v;
  const int * vi;
  const double * vd;
  R_xlen_t n;
  const char * label;
  int buf[AA_NUM_REGION];
} aa_num_input;

static void aa_num_open(aa_num_input * in, aa_operand v) {
  in->v = v.value;
  in->vi = aa_int_like(v.value) ? aa_int_ptr(v.value) : NULL;
  in->vd = aa_int_like(v.value) ? NULL : REAL(v.value);
  in->n = xlength(v.value);
  in->label = v.label;
}

static R_xlen_t aa_num_region(aa_num_input * in, R_xlen_t at,
                             const int ** vi, const double ** vd) {
  const bool resident = in->vi || in->vd;
  const R_xlen_t limit = resident ? AA_NUM_WINDOW : AA_NUM_REGION;
  const R_xlen_t n = in->n - at < limit ? in->n - at : limit;
  if (at) R_CheckUserInterrupt();
  *vi = in->vi ? in->vi + at : NULL;
  *vd = in->vd ? in->vd + at : NULL;
  if (resident) return n;
  *vi = in->buf;
  return aa_int_region(in->v, at, n, in->buf, in->label);
}

static inline double aa_num_value(const int * vi, const double * vd, R_xlen_t i) {
  if (vi) return vi[i] == NA_INTEGER ? NA_REAL : (double)vi[i];
  return vd[i];
}

static void aa_set_build(aa_set * s, aa_operand v) {
  memset(s, 0, sizeof *s);
  s->label = v.label;
  aa_num_input in;
  aa_num_open(&in, v);

  R_xlen_t npresent = 0;
  bool all_int = true;
  double mn = R_PosInf, mx = R_NegInf;
  for (R_xlen_t at = 0, got; at < in.n; at += got) {
    const int * vi;
    const double * vd;
    got = aa_num_region(&in, at, &vi, &vd);
    for (R_xlen_t i = 0; i < got; ++i) {
      const double e = aa_num_value(vi, vd, i);
      if (ISNAN(e)) {
        *aa_missing(s, e) = 1;
        continue;
      }
      if (vd && all_int && !(e >= -INT_MAX && e <= INT_MAX && e == (double)(int)e)) {
        all_int = false;
      }
      if (npresent == 0) s->first = e;
      ++npresent;
      if (e < mn) mn = e;
      if (e > mx) mx = e;
    }
  }

  if (npresent == 0) {
    s->direct = true;
    s->lo_d = 1;
    s->hi_d = 0;
  } else if (all_int && mx - mn + 1 <= fmax(65536.0, 8.0 * (double)npresent)) {
    s->direct = true;
    s->lo = (int)mn;
    s->span = (uint64_t)(mx - mn + 1);
    s->lo_d = mn;
    s->hi_d = mx;
    if (s->span > SIZE_MAX || s->span > R_XLEN_T_MAX) {
      aa_workspace_error(s->label, s->span, sizeof(*s->state)); // # nocov
    }
    s->state = (unsigned char *)R_alloc((size_t)s->span, sizeof(*s->state));
    memset(s->state, 0, (size_t)s->span);
  } else {
    aa_hinit(s, 6);
  }
  if (npresent) {
    for (R_xlen_t at = 0, got; at < in.n; at += got) {
      const int * vi;
      const double * vd;
      got = aa_num_region(&in, at, &vi, &vd);
      if (s->direct) {
        for (R_xlen_t i = 0; i < got; ++i) {
          const double e = aa_num_value(vi, vd, i);
          if (!ISNAN(e)) {
            unsigned char * p = s->state + ((uint32_t)(int)e - (uint32_t)s->lo);
            s->n_present += !*p;
            *p = 1;
          }
        }
      } else {
        for (R_xlen_t i = 0; i < got; ++i) {
          const double e = aa_num_value(vi, vd, i);
          if (!ISNAN(e)) aa_hadd(s, aa_dkey(e));
        }
      }
    }
  }
  s->contiguous = s->n_present != 0 && (uint64_t)s->n_present == s->span;
  s->all_int = all_int;
  s->need = s->n_present + s->na + s->nan;
}

// Seen-tracking scans may run in several threads at once, sharing the states
// and the count: read states atomically, and claim a member (1 -> 2) with an
// atomic exchange so that each is counted once. A member is claimed at most
// once per call, so the atomics cost nothing on the common path.
static inline void aa_claim(aa_set * s, unsigned char * p) {
  unsigned char old;
#ifdef _OPENMP
#pragma omp atomic capture
#endif
  {
    old = *p;
    *p = 2;
  }
  if (old == 1) {
#ifdef _OPENMP
#pragma omp atomic update
#endif
    s->found++;
  }
}

static inline R_xlen_t aa_found(aa_set * s) {
  R_xlen_t f;
#ifdef _OPENMP
#pragma omp atomic read
#endif
  f = s->found;
  return f;
}

typedef struct {
  aa_set * s;
  const int * xi;      // the vector scanned: integer (or logical) ...
  const double * xd;   // ... or double
  bool want;           // membership scan: hit on a member (any) or a non-member (all)
} aa_in_ctx;

#define AA_MEMBER_SCAN(LOOK, X)                                        \
  for (R_xlen_t i = lo; i < hi; i += AA_BLOCK) {                       \
    const R_xlen_t end = (hi - i > AA_BLOCK) ? i + AA_BLOCK : hi;      \
    R_xlen_t n = 0;                                                    \
    for (R_xlen_t k = i; k < end; ++k) {                               \
      n += (*LOOK(s, X[k]) != 0) == want;                              \
    }                                                                  \
    if (n) {                                                           \
      return AA_HIT;                                                   \
    }                                                                  \
  }                                                                    \
  return 0;

// AA_HIT once every member has been seen, in this chunk or any other
#define AA_SEEN_SCAN(LOOK, X)                                          \
  for (R_xlen_t i = lo; i < hi; i += AA_BLOCK) {                       \
    const R_xlen_t end = (hi - i > AA_BLOCK) ? i + AA_BLOCK : hi;      \
    for (R_xlen_t k = i; k < end; ++k) {                               \
      unsigned char * p = LOOK(s, X[k]);                               \
      if (aa_load(p) == 1) {                                           \
        aa_claim(s, p);                                                \
      }                                                                \
    }                                                                  \
    if (aa_found(s) == s->need) {                                      \
      return AA_HIT;                                                   \
    }                                                                  \
  }                                                                    \
  return 0;

#define AA_IN_DISPATCH(SCAN)                                           \
  if (c->xi) {                                                         \
    const int * x = c->xi;                                             \
    if (s->direct) {                                                   \
      SCAN(look_i_direct, x)                                           \
    }                                                                  \
    SCAN(look_i_hash_d, x)                                           \
  }                                                                    \
  const double * x = c->xd;                                            \
  if (s->direct) {                                                     \
    SCAN(look_d_direct, x)                                             \
  }                                                                    \
  SCAN(look_d_hash, x)

static int aa_scan_member(void * vc, R_xlen_t lo, R_xlen_t hi) {
  const aa_in_ctx * c = vc;
  aa_set * s = c->s;
  const bool want = c->want;
  AA_IN_DISPATCH(AA_MEMBER_SCAN)
}

static int aa_scan_seen(void * vc, R_xlen_t lo, R_xlen_t hi) {
  const aa_in_ctx * c = vc;
  aa_set * s = c->s;
  AA_IN_DISPATCH(AA_SEEN_SCAN)
}

static inline bool aa_in_supported(SEXP x) {
  return (TYPEOF(x) == REALSXP || aa_int_like(x)) && !isObject(x);
}

static int aa_numeric_scan(aa_operand x, aa_set * s, bool seen, bool want, int nThread) {
  aa_num_input in;
  aa_num_open(&in, x);
  const aa_scan_fn scan = seen ? aa_scan_seen : aa_scan_member;
  const bool resident = in.vi || in.vd;
  aa_in_ctx c = {.s = s, .want = want};
  for (R_xlen_t at = 0, got; at < in.n; at += got) {
    got = aa_num_region(&in, at, &c.xi, &c.xd);
    const int flags = aa_drive(scan, &c, got, resident ? nThread : 1);
    if (flags & AA_HIT) return flags;
  }
  return 0;
}

static bool aa_numeric_relation(aa_operand x, aa_operand table, bool all, int nThread) {
  const R_xlen_t nx = xlength(x.value), nt = xlength(table.value);
  if (nx == 0) {
    return all;
  }
  if (nt == 0) {
    return false;
  }
  const bool seen = all && nx < nt;
  const bool set_from_x = all ? seen : nx <= nt;
  const aa_operand sv = set_from_x ? x : table;
  const aa_operand scanned = set_from_x ? table : x;

  aa_set s;
  aa_set_build(&s, sv);

  if (seen) {
    if (aa_int_like(scanned.value) && (s.nan || !s.all_int)) {
      return false; // x has a value no integer can match
    }
    const int flags = aa_numeric_scan(scanned, &s, true, false, nThread);
    return (flags & AA_HIT) != 0;
  }

  // Membership scan: any() hits on a member, all() on a non-member. When the
  // members are a run of integers or a single value, membership is a range
  // or equality test, which the vectorised comparison kernel does; it flags
  // missing elements as NA, which here are simply not members.
  int flags;
  if (aa_int_like(scanned.value) && s.direct && s.contiguous && !s.na && aa_int_ptr(scanned.value)) {
    const int b = (int)((int64_t)s.lo + (int64_t)s.span - 1);
    flags = aa_scalar_flags(scanned.value, all ? OP_WB : OP_BW, s.lo, b, 0, 0, nThread);
  } else if (TYPEOF(scanned.value) == REALSXP && s.n_present == 1 && !s.na && !s.nan) {
    flags = aa_scalar_flags(scanned.value, all ? OP_NE : OP_EQ, 0, 0, s.first, 0, nThread);
  } else {
    flags = aa_numeric_scan(scanned, &s, false, !all, nThread);
  }
  if (all) {
    return !(flags & (AA_HIT | AA_NA));
  }
  return (flags & AA_HIT) != 0;
}

SEXP any_all_in(SEXP x, SEXP table, bool all, bool negate, int nThread) {
  if (!aa_in_supported(x) || !aa_in_supported(table)) {
    return R_NilValue;
  }
  // any(!member) == !all(member), and vice versa.
  const bool inclusion = all != negate;
  const aa_operand lhs = {x, "The left operand of `expr`"};
  const aa_operand rhs = {table, "The right operand of `expr`"};
  const bool ans = aa_int_like(x) && aa_int_like(table) ?
    aa_integer_relation(lhs, rhs, inclusion, nThread) :
    aa_numeric_relation(lhs, rhs, inclusion, nThread);
  return ScalarLogical(ans != negate);
}
