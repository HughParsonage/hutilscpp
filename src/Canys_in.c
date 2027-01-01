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
  bool dbl;              // keys compare as doubles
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

static inline uint64_t aa_ikey(int v) {
  return (uint64_t)(uint32_t)v;
}

static inline uint64_t aa_hash(const aa_set * s, uint64_t key) {
  return (key * 0x9E3779B97F4A7C15ULL) >> s->shift;
}

static inline unsigned char * aa_hfind(aa_set * s, uint64_t key) {
  uint64_t h = aa_hash(s, key);
  while (s->hstate[h]) {
    if (s->keys[h] == key) {
      return s->hstate + h;
    }
    h = (h + 1) & s->mask;
  }
  return &s->zero;
}

static void aa_hinit(aa_set * s, int bits) {
  const uint64_t m = (uint64_t)1 << bits;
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

static inline unsigned char * look_i_hash_i(aa_set * s, int v) {
  return v == NA_INTEGER ? &s->na : aa_hfind(s, aa_ikey(v));
}

static inline unsigned char * look_i_hash_d(aa_set * s, int v) {
  return v == NA_INTEGER ? &s->na : aa_hfind(s, aa_dkey((double)v));
}

static inline unsigned char * look_d_hash(aa_set * s, double v) {
  return ISNAN(v) ? aa_missing(s, v) : aa_hfind(s, aa_dkey(v));
}

// The values of v (integer, logical, or double) as a set. Memory comes from
// R_alloc, so is released when the .Call returns, even on error.
static void aa_set_build(aa_set * s, SEXP v, bool dbl) {
  memset(s, 0, sizeof *s);
  s->dbl = dbl;
  const R_xlen_t n = xlength(v);
  const int * vi = aa_int_like(v) ? aa_ints(v) : NULL;
  const double * vd = vi ? NULL : REAL(v);

  // Pass 1: missing members; whether the others are all integers, and their range
  R_xlen_t npresent = 0;
  bool all_int = true;
  double mn = R_PosInf, mx = R_NegInf;
  for (R_xlen_t i = 0; i < n; ++i) {
    double e;
    if (vi) {
      if (vi[i] == NA_INTEGER) {
        s->na = 1;
        continue;
      }
      e = vi[i];
    } else {
      e = vd[i];
      if (ISNAN(e)) {
        if (aa_isNA(e)) {
          s->na = 1;
        } else {
          s->nan = 1;
        }
        continue;
      }
      if (all_int && !(e >= -INT_MAX && e <= INT_MAX && e == (double)(int)e)) {
        all_int = false;
      }
    }
    if (npresent == 0) {
      s->first = e;
    }
    ++npresent;
    if (e < mn) mn = e;
    if (e > mx) mx = e;
  }

  if (npresent == 0) {
    // only missing members: nothing is in range
    s->direct = true;
    s->lo_d = 1;
    s->hi_d = 0;
  } else if (all_int && mx - mn + 1 <= fmax(65536.0, 8.0 * (double)npresent)) {
    s->direct = true;
    s->lo = (int)mn;
    s->span = (uint64_t)(mx - mn + 1);
    s->lo_d = mn;
    s->hi_d = mx;
    s->state = (unsigned char *)R_alloc(s->span, sizeof(unsigned char));
    memset(s->state, 0, s->span);
    for (R_xlen_t i = 0; i < n; ++i) {
      int e;
      if (vi) {
        if (vi[i] == NA_INTEGER) continue;
        e = vi[i];
      } else {
        if (ISNAN(vd[i])) continue;
        e = (int)vd[i];
      }
      unsigned char * p = s->state + ((uint32_t)e - (uint32_t)s->lo);
      if (*p == 0) {
        *p = 1;
        s->n_present++;
      }
    }
    s->contiguous = (uint64_t)s->n_present == s->span;
  } else {
    aa_hinit(s, 6);
    for (R_xlen_t i = 0; i < n; ++i) {
      if (vi) {
        if (vi[i] == NA_INTEGER) continue;
        aa_hadd(s, dbl ? aa_dkey((double)vi[i]) : aa_ikey(vi[i]));
      } else {
        if (ISNAN(vd[i])) continue;
        aa_hadd(s, aa_dkey(vd[i]));
      }
    }
  }
  s->all_int = all_int;
  s->need = s->n_present + s->na + s->nan;
}

// Seen-tracking scans may run in several threads at once, sharing the states
// and the count: read states atomically, and claim a member (1 -> 2) with an
// atomic exchange so that each is counted once. A member is claimed at most
// once per call, so the atomics cost nothing on the common path.
static inline unsigned char aa_load(const unsigned char * p) {
  unsigned char v;
#ifdef _OPENMP
#pragma omp atomic read
#endif
  v = *p;
  return v;
}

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
  bool seen;           // seen-tracking scan (else membership scan)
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
    if (s->dbl) {                                                      \
      SCAN(look_i_hash_d, x)                                           \
    }                                                                  \
    SCAN(look_i_hash_i, x)                                             \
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

SEXP any_all_in(SEXP x, SEXP table, bool all, int nThread) {
  if (!aa_in_supported(x) || !aa_in_supported(table)) {
    return R_NilValue;
  }
  const R_xlen_t nx = xlength(x), nt = xlength(table);
  if (nx == 0) {
    return ScalarLogical(all ? TRUE : FALSE);
  }
  if (nt == 0) {
    return ScalarLogical(FALSE);
  }
  const bool dbl = TYPEOF(x) == REALSXP || TYPEOF(table) == REALSXP;
  const bool seen = all && nx < nt;
  const bool set_from_x = all ? seen : nx <= nt;
  SEXP sv = set_from_x ? x : table;
  SEXP scanned = set_from_x ? table : x;

  aa_set s;
  aa_set_build(&s, sv, dbl);

  if (seen) {
    if (aa_int_like(scanned) && (s.nan || !s.all_int)) {
      return ScalarLogical(FALSE); // x has a value no integer can match
    }
    aa_in_ctx c = {&s, NULL, NULL, true, false};
    if (aa_int_like(scanned)) {
      c.xi = aa_ints(scanned);
    } else {
      c.xd = REAL(scanned);
    }
    const int flags = aa_drive(aa_scan_seen, &c, nt, nThread);
    return ScalarLogical((flags & AA_HIT) ? TRUE : FALSE);
  }

  // Membership scan: any() hits on a member, all() on a non-member. When the
  // members are a run of integers or a single value, membership is a range
  // or equality test, which the vectorised comparison kernel does; it flags
  // missing elements as NA, which here are simply not members.
  const R_xlen_t n = xlength(scanned);
  int flags;
  if (aa_int_like(scanned) && s.direct && s.contiguous && !s.na) {
    const int b = (int)((int64_t)s.lo + (int64_t)s.span - 1);
    flags = aa_scalar_flags(scanned, all ? OP_WB : OP_BW, s.lo, b, 0, 0, nThread);
  } else if (TYPEOF(scanned) == REALSXP && s.n_present == 1 && !s.na && !s.nan) {
    flags = aa_scalar_flags(scanned, all ? OP_NE : OP_EQ, 0, 0, s.first, 0, nThread);
  } else {
    aa_in_ctx c = {&s, NULL, NULL, false, !all};
    if (aa_int_like(scanned)) {
      c.xi = aa_ints(scanned);
    } else {
      c.xd = REAL(scanned);
    }
    flags = aa_drive(aa_scan_member, &c, n, nThread);
  }
  if (all) {
    return ScalarLogical((flags & (AA_HIT | AA_NA)) ? FALSE : TRUE);
  }
  return ScalarLogical((flags & AA_HIT) ? TRUE : FALSE);
}
