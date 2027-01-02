#include "anys.h"
#include <stdio.h>

#define IM_REGION 4096
#define IM_WINDOW 16777216
#define IM_BYTE_MARKS_MAX 65536
#define IM_PAR_COVER_MAX 65536

enum im_kind { IM_EMPTY, IM_RANGE, IM_ONE, IM_TWO, IM_THREE, IM_FOUR,
               IM_TABLE, IM_HASH };

typedef struct {
  enum im_kind kind;
  int lo;
  uint32_t last;          // Largest unsigned offset, inclusive
  int keys[4];
  uint64_t mask;
  unsigned char * table;
  uint32_t * hash;
  int shift;
  bool has_zero;         // Zero is the empty-slot sentinel in the hash
  int direction;         // Known order of unique keys: +1, -1, or unknown (0)
  uint64_t slots;        // Addressable slots, including any holes
  uint64_t need;         // Number of distinct keys
  const char * label;
} im_domain;

typedef struct {
  SEXP vector;
  const int * data;
  R_xlen_t n;
  const char * label;
  int buf[IM_REGION];
} im_input;

static void im_open(im_input * in, aa_operand x) {
  in->vector = x.value;
  in->data = aa_int_ptr(x.value);
  in->n = xlength(x.value);
  in->label = x.label;
}

static const int * im_block(im_input * in, R_xlen_t at, R_xlen_t limit, R_xlen_t * n) {
  if (!in->data && limit > IM_REGION) limit = IM_REGION;
  *n = in->n - at < limit ? in->n - at : limit;
  if (at) {
    R_CheckUserInterrupt();
  }
  if (in->data) {
    return in->data + at;
  }
  *n = aa_int_region(in->vector, at, *n, in->buf, in->label);
  return in->buf;
}

static const int * im_region(im_input * in, R_xlen_t at, R_xlen_t * n) {
  return im_block(in, at, IM_WINDOW, n);
}

static void * im_alloc(uint64_t n, size_t size, bool clear, const char * label) {
  if (n > SIZE_MAX / size || n > (uint64_t)R_XLEN_T_MAX / size) {
    aa_workspace_error(label, n, size); // # nocov
  }
  void * p = R_alloc((size_t)n, (int)size);
  if (clear && n) {
    memset(p, 0, (size_t)n * size);
  }
  return p;
}

static uint32_t im_offset(const im_domain * d, int v) {
  return (uint32_t)v - (uint32_t)d->lo;
}

static void im_range(im_domain * d, int from, int to) {
  d->kind = IM_RANGE;
  d->direction = from <= to ? 1 : -1;
  d->lo = from <= to ? from : to;
  d->last = im_offset(d, from <= to ? to : from);
  d->slots = d->need = (uint64_t)d->last + 1;
}

static uint64_t im_hash_probe(const im_domain * d, uint32_t key) {
  uint64_t i = (key * UINT64_C(0x9E3779B97F4A7C15)) >> d->shift;
  const uint64_t mask = d->slots - 2;
  while (d->hash[i] && d->hash[i] != key) {
    i = (i + 1) & mask;
  }
  return i;
}

static bool im_hash_add(im_domain * d, int v) {
  const uint32_t key = (uint32_t)v;
  if (key == 0) {
    if (d->has_zero) {
      return false;
    }
    d->has_zero = true;
    ++d->need;
    return true;
  }
  if (d->hash == NULL) {
    d->shift = 58;
    d->slots = 65;
    d->hash = im_alloc(64, sizeof(*d->hash), true, d->label);
  }
  uint64_t i = im_hash_probe(d, key);
  if (d->hash[i]) {
    return false;
  }
  const uint64_t capacity = d->slots - 1;
  if (d->need - d->has_zero >= capacity * 2 / 3) {
    const uint32_t * old = d->hash;
    --d->shift;
    d->slots = 2 * capacity + 1;
    d->hash = im_alloc(2 * capacity, sizeof(*d->hash), true, d->label);
    for (uint64_t j = 0; j < capacity; ++j) {
      if (old[j]) {
        d->hash[im_hash_probe(d, old[j])] = old[j];
      }
    }
    i = im_hash_probe(d, key);
  }
  d->hash[i] = key;
  ++d->need;
  return true;
}

// A small set needs neither a hash nor a table. Build it in input order so
// per-key counts can use its slot numbers directly.
static bool im_add_small(im_domain * d, int v) {
  for (uint64_t i = 0; i < d->need; ++i) {
    if (d->keys[i] == v) return true;
  }
  if (d->need == 4) return false;
  d->keys[d->need++] = v;
  return true;
}

static void im_finish_small(im_domain * d) {
  d->slots = d->need;
  d->kind = d->need ? IM_ONE + (int)d->need - 1 : IM_EMPTY;
  int lo = d->keys[0], hi = lo;
  for (uint64_t i = 1; i < d->need; ++i) {
    const int v = d->keys[i];
    if (v < lo) lo = v;
    if (v > hi) hi = v;
  }
  if ((int64_t)hi - lo + 1 == (int64_t)d->need && d->need > 1) {
    im_range(d, lo, hi);
    d->direction = 0; // The original keys may be shuffled or duplicated.
  }
}

static int im_elt(SEXP x, R_xlen_t i) {
  return TYPEOF(x) == LGLSXP ? LOGICAL_ELT(x, i) : INTEGER_ELT(x, i);
}

static bool im_sequence(im_input * in, int first, int last) {
  const int64_t distance = (int64_t)last - first;
  if (distance != in->n - 1 && -distance != in->n - 1) return false;
  const uint32_t step = distance > 0 ? 1 : UINT32_MAX;
  uint32_t expected = (uint32_t)first;
  for (R_xlen_t at = 0, got; at < in->n; at += got) {
    const int * p = im_region(in, at, &got);
    for (R_xlen_t j = 0; j < got; ++j, expected += step) {
      if ((uint32_t)p[j] != expected) return false;
    }
  }
  return true;
}

static bool im_try_small(im_input * in, im_domain * d) {
  for (R_xlen_t at = 0, got; at < in->n; at += got) {
    const int * p = im_region(in, at, &got);
    for (R_xlen_t j = 0; j < got; ++j) {
      if (!im_add_small(d, p[j])) {
        d->need = 0;
        return false;
      }
    }
  }
  im_finish_small(d);
  return true;
}

static im_domain im_prepare(aa_operand operand) {
  im_domain d = {.label = operand.label};
  const SEXP x = operand.value;
  const R_xlen_t n = xlength(x);
  if (n <= 4) {
    const int * p = aa_int_ptr(x);
    for (R_xlen_t i = 0; i < n; ++i) im_add_small(&d, p ? p[i] : im_elt(x, i));
    im_finish_small(&d);
    return d;
  }

  im_input in;
  im_open(&in, operand);
  const int first = in.data ? in.data[0] : im_elt(x, 0);
  const int last = in.data ? in.data[n - 1] : im_elt(x, n - 1);
  if (im_sequence(&in, first, last)) {
    im_range(&d, first, last);
    return d;
  }
  if (im_try_small(&in, &d)) return d;

  int lo = first, hi = first;
  for (R_xlen_t at = 0, got; at < n; at += got) {
    const int * p = im_region(&in, at, &got);
    for (R_xlen_t j = 0; j < got; ++j) {
      const int v = p[j];
      if (v < lo) lo = v;
      if (v > hi) hi = v;
    }
  }

  d.lo = lo;
  d.last = im_offset(&d, hi);
  const uint64_t span = (uint64_t)d.last + 1;
  if (span <= 65536 || span <= 8 * (uint64_t)n) {
    d.kind = IM_TABLE;
    d.slots = span;
    d.table = im_alloc(span, sizeof(*d.table), true, d.label);
    for (R_xlen_t at = 0, got; at < n; at += got) {
      const int * p = im_region(&in, at, &got);
      for (R_xlen_t j = 0; j < got; ++j) {
        unsigned char * present = d.table + im_offset(&d, p[j]);
        d.need += !*present;
        *present = 1;
      }
    }
    if (span <= 64 && d.need != span) {
      for (uint64_t i = 0; i < span; ++i) {
        d.mask |= (uint64_t)d.table[i] << i;
      }
    }
  } else {
    d.kind = IM_HASH;
    for (R_xlen_t at = 0, got; at < n; at += got) {
      const int * p = im_region(&in, at, &got);
      for (R_xlen_t j = 0; j < got; ++j) {
        im_hash_add(&d, p[j]);
      }
    }
  }
  if (d.need == span) {
    d.kind = IM_RANGE;
  }
  return d;
}

// Value lookups return one-based slots. Zero is reserved for outsiders.
// Callers resolve empty domains before dispatching a scan.
// # nocov start
static inline uint64_t im_slot_empty(const im_domain * d, int v) {
  (void)d;
  (void)v;
  return 0;
}
// # nocov end

static inline uint64_t im_slot_range(const im_domain * d, int v) {
  const uint32_t u = im_offset(d, v);
  return u <= d->last ? (uint64_t)u + 1 : 0;
}

static inline uint64_t im_slot_one(const im_domain * d, int v) {
  return v == d->keys[0];
}

static inline uint64_t im_slot_two(const im_domain * d, int v) {
  return (v == d->keys[0]) + 2U * (v == d->keys[1]);
}

static inline uint64_t im_slot_three(const im_domain * d, int v) {
  return im_slot_two(d, v) + 3U * (v == d->keys[2]);
}

static inline uint64_t im_slot_four(const im_domain * d, int v) {
  return im_slot_three(d, v) + 4U * (v == d->keys[3]);
}

static inline uint64_t im_bit(uint64_t slot) {
  return (UINT64_C(1) << ((slot - 1) & 63)) * (slot != 0);
}

static inline uint64_t im_slot_table(const im_domain * d, int v) {
  const uint32_t u = im_offset(d, v);
  return u <= d->last && d->table[u] ? (uint64_t)u + 1 : 0;
}

static inline uint64_t im_slot_hash(const im_domain * d, int v) {
  if (v == 0) {
    return d->has_zero ? d->slots : 0;
  }
  const uint64_t i = im_hash_probe(d, (uint32_t)v);
  return d->hash[i] ? i + 1 : 0;
}

#define IM_NONEMPTY_KINDS(X) \
  X(RANGE, range) X(ONE, one) X(TWO, two) \
  X(THREE, three) X(FOUR, four) X(TABLE, table) X(HASH, hash)

typedef void (*im_slots_fn)(const im_domain *, const int *, R_xlen_t, uint64_t *);

#define IM_SLOT_BLOCK(kind, name) \
static void im_slots_ ## name(const im_domain * d, const int * x, R_xlen_t n, uint64_t * out) { \
  for (R_xlen_t i = 0; i < n; ++i) out[i] = im_slot_ ## name(d, x[i]); \
}
IM_SLOT_BLOCK(EMPTY, empty) // # nocov
IM_NONEMPTY_KINDS(IM_SLOT_BLOCK)

#define IM_SLOT_CASE(kind, name) case IM_ ## kind: return im_slots_ ## name;
static im_slots_fn im_slot_kernel(const im_domain * d) {
  switch (d->kind) {
  case IM_EMPTY: return im_slots_empty; // # nocov
    IM_NONEMPTY_KINDS(IM_SLOT_CASE)
  }
  return NULL; // # nocov
}

// These forms only answer membership, so the compiler can reduce several
// independent comparisons at once without computing a slot number.
#define IM_HAS_empty(d, v) ((void)(d), (void)(v), false)
#define IM_HAS_range(d, v) (im_offset(d, v) <= (d)->last)
#define IM_HAS_one(d, v) ((v) == (d)->keys[0])
#define IM_HAS_two(d, v) (IM_HAS_one(d, v) | ((v) == (d)->keys[1]))
#define IM_HAS_three(d, v) (IM_HAS_two(d, v) | ((v) == (d)->keys[2]))
#define IM_HAS_four(d, v) (IM_HAS_three(d, v) | ((v) == (d)->keys[3]))
#define IM_HAS_table(d, v) (im_slot_table(d, v) != 0)
#define IM_HAS_hash(d, v) (im_slot_hash(d, v) != 0)

#define IM_BITS_empty(d, v) ((void)(d), (void)(v), UINT64_C(0))
#define IM_BITS_range(d, v) im_bit(im_slot_range(d, v))
#define IM_BITS_one(d, v) ((uint64_t)IM_HAS_one(d, v))
#define IM_BITS_two(d, v) (IM_BITS_one(d, v) | (2U * ((v) == (d)->keys[1])))
#define IM_BITS_three(d, v) (IM_BITS_two(d, v) | (4U * ((v) == (d)->keys[2])))
#define IM_BITS_four(d, v) (IM_BITS_three(d, v) | (8U * ((v) == (d)->keys[3])))
#define IM_BITS_table(d, v) im_bit(im_slot_table(d, v))
#define IM_BITS_hash(d, v) im_bit(im_slot_hash(d, v))

enum im_mode { IM_WITNESS, IM_POSITION, IM_COUNT, IM_DIAGNOSE,
               IM_COVER, IM_EQUAL, IM_CHECK, IM_TALLY };

typedef struct {
  const im_domain * d;
  const int * x;
  enum im_mode mode;
  bool want;
  bool threaded;
  R_xlen_t origin;
  R_xlen_t first;
  R_xlen_t inside;
  R_xlen_t outside;
  R_xlen_t progress;
  uint64_t small_seen;
  uint64_t goal;
  uint64_t found;
  uint64_t * seen;
  unsigned char * bytes;
  const R_xlen_t * rank;
  R_xlen_t * counts;
  int * int_counts;
} im_scan;

// The fixed-length loop enables automatic vectorisation at ordinary -O2.
// Only a decisive block is revisited, for its first witness.
#define IM_MEMBER_SCAN(kind, name) \
static int im_members_ ## name(void * ctx, R_xlen_t lo, R_xlen_t hi) { \
  im_scan * c = ctx; \
  const im_domain * d = c->d; \
  const int * x = c->x; \
  for (R_xlen_t i = lo; i < hi; ) { \
    const int n = hi - i >= AA_BLOCK ? AA_BLOCK : (int)(hi - i); \
    const int * p = x + i; \
    unsigned int count = 0; \
    if (n == AA_BLOCK) { \
      for (int j = 0; j < AA_BLOCK; ++j) count += IM_HAS_ ## name(d, p[j]); \
    } else { \
      for (int j = 0; j < n; ++j) count += IM_HAS_ ## name(d, p[j]); \
    } \
    const bool hit = c->want ? count > 0 : count < (unsigned int)n; \
    if (c->mode == IM_WITNESS) { \
      if (hit) return AA_HIT; \
    } else if (c->mode == IM_POSITION) { \
      if (hit) { \
        int j = 0; \
        while (IM_HAS_ ## name(d, p[j]) != c->want) ++j; \
        c->first = c->origin + i + j + 1; \
        return AA_HIT; \
      } \
    } else { \
      c->inside += count; \
      if (c->mode == IM_DIAGNOSE && c->first == 0 && hit) { \
        int j = 0; \
        while (IM_HAS_ ## name(d, p[j])) ++j; \
        c->first = c->origin + i + j + 1; \
      } \
    } \
    i += n; \
  } \
  return 0; \
}
IM_MEMBER_SCAN(EMPTY, empty) // # nocov
IM_NONEMPTY_KINDS(IM_MEMBER_SCAN)

static uint64_t im_mark_small(im_scan * c, uint64_t bits) {
#ifdef _OPENMP
  if (c->threaded) {
    uint64_t seen;
#pragma omp atomic capture
    { c->small_seen |= bits; seen = c->small_seen; }
    return seen;
  }
#endif
  return c->small_seen |= bits;
}

static inline bool im_claim_word(im_scan * c, uint64_t slot) {
  const uint64_t bit = im_bit(slot);
  uint64_t * word = c->seen + ((slot - 1) >> 6);
#ifdef _OPENMP
  if (c->threaded) {
    uint64_t old;
#pragma omp atomic read
    old = *word;
    if (old & bit) return false;
#pragma omp atomic capture
    { old = *word; *word |= bit; }
    return !(old & bit);
  }
#endif
  if (*word & bit) return false;
  *word |= bit;
  return true;
}

static inline bool im_claim_byte(im_scan * c, uint64_t slot) {
  unsigned char * mark = c->bytes + slot - 1;
#ifdef _OPENMP
  if (c->threaded) {
    unsigned char old;
#pragma omp atomic read
    old = *mark;
    if (old) return false;
#pragma omp atomic capture
    { old = *mark; *mark = 1; }
    return !old;
  }
#endif
  if (*mark) return false;
  *mark = 1;
  return true;
}

static void im_add_found(im_scan * c, uint64_t found) {
#ifdef _OPENMP
  if (c->threaded) {
    if (found) {
#pragma omp atomic update
      c->found += found;
    }
    return;
  }
#endif
  c->found += found;
}

static uint64_t im_found(im_scan * c) {
#ifdef _OPENMP
  if (c->threaded) {
    uint64_t found;
#pragma omp atomic read
    found = c->found;
    return found;
  }
#endif
  return c->found;
}

static R_xlen_t im_rank(const im_domain * d, const R_xlen_t * rank, uint64_t slot) {
  if (rank) return rank[slot - 1] - 1;
  return (R_xlen_t)(d->direction < 0 ? d->need - slot : slot - 1);
}

// Once only one key remains, a coverage scan can finish with the same
// equality kernel used by first_in(), including on another worker's chunk.
static bool im_cover_last(im_scan * c, uint64_t remaining, R_xlen_t lo, R_xlen_t hi) {
  unsigned int bit = 0;
  while ((remaining >> bit) != 1) ++bit;
  const im_domain * d = c->d;
  const bool fixed = d->kind >= IM_ONE && d->kind <= IM_FOUR;
  const int key = fixed ? d->keys[bit] : (int)((int64_t)d->lo + bit);
  const im_domain one = {.keys = {key}};
  im_scan witness = {.d = &one, .x = c->x, .mode = IM_WITNESS, .want = true};
  if (!im_members_one(&witness, lo, hi)) return false;
  im_mark_small(c, remaining);
  return true;
}

// Small-domain coverage merges one mask per block. Larger coverage keeps
// immutable membership separate from the seen bits. Equality and diagnostics
// stop this scan after coverage and use the membership reduction for the rest.
#define IM_TRACK_SCAN(kind, name, storage) \
static int im_track_ ## name ## _ ## storage(void * ctx, R_xlen_t lo, R_xlen_t hi) { \
  im_scan * c = ctx; \
  const im_domain * d = c->d; \
  const int * x = c->x; \
  const bool small = d->slots <= 64; \
  for (R_xlen_t i = lo; i < hi; ) { \
    const R_xlen_t end = hi - i >= AA_BLOCK ? i + AA_BLOCK : hi; \
    uint64_t bits = 0, found = 0; \
    if (c->mode == IM_TALLY) { \
      for (; i < end; ++i) { \
        const uint64_t slot = im_slot_ ## name(d, x[i]); \
        if (slot) { \
          const R_xlen_t rank = im_rank(d, c->rank, slot); \
          if (c->int_counts) ++c->int_counts[rank]; \
          else ++c->counts[rank]; \
        } else { \
          ++c->outside; \
        } \
      } \
      continue; \
    } \
    if (c->mode == IM_COVER && small) { \
      for (; i < end; ++i) bits |= IM_BITS_ ## name(d, x[i]); \
    } else if (c->mode == IM_COVER) { \
      for (; i < end; ++i) { \
        const uint64_t slot = im_slot_ ## name(d, x[i]); \
        if (slot) found += im_claim_ ## storage(c, slot); \
      } \
    } else { \
      for (; i < end; ++i) { \
        const uint64_t slot = im_slot_ ## name(d, x[i]); \
        if (!slot) { \
          if (c->mode == IM_EQUAL) { \
            c->first = c->origin + i + 1; \
            return AA_HIT; \
          } \
          if (c->first == 0) c->first = c->origin + i + 1; \
          ++c->outside; \
        } else if (small) { \
          bits |= im_bit(slot); \
        } else { \
          found += im_claim_ ## storage(c, slot); \
        } \
      } \
      c->progress = c->origin + end; \
    } \
    if (small) { \
      const uint64_t remaining = c->goal ^ im_mark_small(c, bits); \
      if (remaining == 0) return AA_HIT; \
      if (c->mode == IM_COVER && (remaining & (remaining - 1)) == 0) { \
        return im_cover_last(c, remaining, end, hi) ? AA_HIT : 0; \
      } \
    } else { \
      im_add_found(c, found); \
      if (im_found(c) == d->need) return AA_HIT; \
    } \
  } \
  return 0; \
}
#define IM_TRACK_WORD(kind, name) IM_TRACK_SCAN(kind, name, word)
IM_TRACK_WORD(EMPTY, empty) // # nocov
IM_NONEMPTY_KINDS(IM_TRACK_WORD)
IM_TRACK_SCAN(RANGE, range, byte)
IM_TRACK_SCAN(TABLE, table, byte)
IM_TRACK_SCAN(HASH, hash, byte)

#define IM_MEMBER_CASE(kind, name) case IM_ ## kind: return im_members_ ## name;
#define IM_TRACK_CASE(kind, name) case IM_ ## kind: return im_track_ ## name ## _word;
static aa_scan_fn im_kernel(const im_scan * c) {
  if (c->mode < IM_COVER) {
    switch (c->d->kind) {
    case IM_EMPTY: return im_members_empty; // # nocov
      IM_NONEMPTY_KINDS(IM_MEMBER_CASE)
    }
  }
  if (c->bytes) {
    if (c->d->kind == IM_RANGE) return im_track_range_byte;
    if (c->d->kind == IM_TABLE) return im_track_table_byte;
    return im_track_hash_byte;
  }
  switch (c->d->kind) {
  case IM_EMPTY: return im_track_empty_word; // # nocov
    IM_NONEMPTY_KINDS(IM_TRACK_CASE)
  }
  return NULL; // # nocov
}

static bool im_run(aa_operand x, im_scan * c, R_xlen_t start, int nThread) {
  im_input in;
  im_open(&in, x);
  const aa_scan_fn scan = im_kernel(c);
  // With many required keys, contention on first claims outweighs the gain
  // from parallel coverage. Membership-only reads can still parallelise.
  if (c->mode == IM_COVER && c->d->need > IM_PAR_COVER_MAX) nThread = 1;
  c->threaded = in.data && nThread > 1 && in.n - start >= AA_PAR_MIN_N;
  for (R_xlen_t at = start, got; at < in.n; at += got) {
    c->x = im_region(&in, at, &got);
    c->origin = at;
    if (aa_drive(scan, c, got, in.data ? nThread : 1) & AA_HIT) {
      return true;
    }
  }
  return false;
}

static uint64_t im_goal(const im_domain * d) {
  if (d->kind == IM_TABLE) return d->mask;
  return d->slots == 64 ? UINT64_MAX : (UINT64_C(1) << d->slots) - 1;
}

static void im_allocate_marks(im_scan * c) {
  const uint64_t slots = c->d->slots;
  if (slots <= IM_BYTE_MARKS_MAX) {
    c->bytes = im_alloc(slots, sizeof(*c->bytes), true, c->d->label);
  } else {
    c->seen = im_alloc((slots + 63) / 64, sizeof(*c->seen), true, c->d->label);
  }
}

static im_scan im_coverage(const im_domain * d, enum im_mode mode, bool marks) {
  im_scan c = {0};
  c.d = d;
  c.mode = mode;
  if (d->slots <= 64) {
    c.goal = im_goal(d);
  } else if (marks) {
    im_allocate_marks(&c);
  }
  return c;
}

static bool im_relation(aa_operand x, aa_operand y, const im_domain * range, bool all, int nThread) {
  const R_xlen_t nx = xlength(x.value);
  const uint64_t ny = range ? range->need : (uint64_t)xlength(y.value);
  if (nx == 0 || ny == 0) return all && nx == 0;
  const bool index_x = !range && (all ? (uint64_t)nx < ny : (uint64_t)nx <= ny);
  const im_domain d = range ? *range : im_prepare(index_x ? x : y);
  if (index_x && all) {
    im_scan c = im_coverage(&d, IM_COVER, true);
    return im_run(y, &c, 0, nThread);
  }
  im_scan c = {.d = &d, .mode = IM_WITNESS, .want = !all};
  return all != im_run(index_x ? y : x, &c, 0, nThread);
}

bool aa_integer_relation(aa_operand x, aa_operand y, bool all, int nThread) {
  return im_relation(x, y, NULL, all, nThread);
}

static bool im_plain_integer(SEXP x) {
  if (TYPEOF(x) != INTSXP || isObject(x) || isS4(x)) return false;
#if R_VERSION >= R_Version(4, 6, 0)
  const R_xlen_t n = R_getAttribCount(x);
  return n == 0 || (n == 1 && R_hasAttrib(x, R_NamesSymbol));
#else
  SEXP attr = ATTRIB(x);
  return attr == R_NilValue || (TAG(attr) == R_NamesSymbol && CDR(attr) == R_NilValue);
#endif
}

static void im_require_unclassed(SEXP x, const char * arg, const char * expected) {
  if (isS4(x)) {
    error("`%s` was an S4 object, but must be %s.", arg, expected);
  }
  if (getAttrib(x, R_DimSymbol) != R_NilValue) {
    error("`%s` had a `dim` attribute, but must be %s.", arg, expected);
  }
  if (isObject(x)) {
    if (inherits(x, "hutilscpp_setrange")) {
      error("`%s` was a `setrange()` descriptor, but must be %s.", arg, expected);
    }
    SEXP cls = getAttrib(x, R_ClassSymbol);
    if (TYPEOF(cls) == STRSXP && xlength(cls)) {
      error("`%s` had class '%.80s', but must be %s.", arg, CHAR(STRING_ELT(cls, 0)), expected);
    }
    error("`%s` was marked as an object without a class name, but must be %s.", arg, expected); // # nocov
  }
}

static void im_require_integer(SEXP x, const char * arg, bool allow_range) {
  if (im_plain_integer(x)) {
    return;
  }
  const char * expected = allow_range ? "a plain integer vector or a `setrange()` descriptor" :
    "a plain integer vector";
  if (TYPEOF(x) != INTSXP) {
    error("`%s` was type '%s', but must be %s.", arg, type2char(TYPEOF(x)), expected);
  }
  im_require_unclassed(x, arg, expected);
#if R_VERSION >= R_Version(4, 6, 0)
  SEXP names = PROTECT(R_getAttribNames(x));
  for (R_xlen_t i = 0; i < xlength(names); ++i) {
    const char * name = CHAR(STRING_ELT(names, i));
    if (strcmp(name, "names") != 0) {
      error("`%s` had attribute '%.80s', but must be %s. Plain integer vectors may only have names.",
            arg, name, expected);
    }
  }
  UNPROTECT(1); // # nocov
#else
  for (SEXP attr = ATTRIB(x); attr != R_NilValue; attr = CDR(attr)) {
    if (TAG(attr) != R_NamesSymbol) {
      error("`%s` had attribute '%.80s', but must be %s. Plain integer vectors may only have names.",
            arg, CHAR(PRINTNAME(TAG(attr))), expected);
    }
  }
#endif
  error("`%s` had unsupported attributes, but must be %s.", arg, expected); // # nocov
}

static int im_whole(SEXP x, const char * arg, int min) {
  const SEXPTYPE type = TYPEOF(x);
  if (type != INTSXP && type != REALSXP) {
    error("`%s` was type '%s', but must be a single whole number from %d through %d.",
          arg, type2char(type), min, INT_MAX);
  }
  im_require_unclassed(x, arg, "one unclassed numeric value without dimensions");
  if (xlength(x) != 1) {
    error("`%s` had length %lld, but must be a single whole number from %d through %d.",
          arg, (long long)xlength(x), min, INT_MAX);
  }
  const int iv = type == INTSXP ? INTEGER_ELT(x, 0) : NA_INTEGER;
  const double v = type == REALSXP ? REAL_ELT(x, 0) : (iv == NA_INTEGER ? NA_REAL : (double)iv);
  if (v >= min && v <= INT_MAX && v == (double)(int)v) {
    return (int)v;
  }
  char number[32];
  const char * shown = number;
  if (ISNA(v)) {
    shown = "NA";
  } else if (ISNAN(v)) {
    shown = "NaN";
  } else if (v == R_PosInf) {
    shown = "Inf";
  } else if (v == R_NegInf) {
    shown = "-Inf";
  } else {
    snprintf(number, sizeof number, "%.17g", v);
  }
  error("`%s` was %s, but must be a single whole number from %d through %d.", arg, shown, min, INT_MAX);
}

SEXP Csetrange(SEXP from, SEXP to) {
  const int lo = im_whole(from, "from", -INT_MAX);
  const int hi = im_whole(to, "to", -INT_MAX);
  SEXP ans = PROTECT(allocVector(INTSXP, 2));
  INTEGER(ans)[0] = lo;
  INTEGER(ans)[1] = hi;
  SEXP cls = PROTECT(mkString("hutilscpp_setrange"));
  classgets(ans, cls);
  UNPROTECT(2);
  return ans;
}

static bool im_as_range(SEXP y, im_domain * d) {
  if (!inherits(y, "hutilscpp_setrange")) {
    im_require_integer(y, "y", true);
    return false;
  }
  if (TYPEOF(y) != INTSXP) {
    error("`y` was type '%s', but a `setrange()` descriptor must have integer endpoints.",
          type2char(TYPEOF(y)));
  }
  if (xlength(y) != 2) {
    error("`y` had length %lld, but a `setrange()` descriptor must have two endpoints.",
          (long long)xlength(y));
  }
  const R_xlen_t classes = xlength(getAttrib(y, R_ClassSymbol));
  if (classes != 1) {
    error("`y` had %lld classes, but must have the single class returned by `setrange()`.",
          (long long)classes);
  }
  if (isS4(y)) {
    error("`y` was an S4 object, but a `setrange()` descriptor must be an S3 integer vector.");
  }
  if (getAttrib(y, R_DimSymbol) != R_NilValue) {
    error("`y` had a `dim` attribute, but a `setrange()` descriptor must be a vector without dimensions.");
  }
  const int from = INTEGER_ELT(y, 0);
  if (from == NA_INTEGER) {
    error("`y` had NA at its first endpoint, but a `setrange()` descriptor must have non-missing endpoints.");
  }
  const int to = INTEGER_ELT(y, 1);
  if (to == NA_INTEGER) {
    error("`y` had NA at its second endpoint, but a `setrange()` descriptor must have non-missing endpoints.");
  }
  d->label = "`y`";
  im_range(d, from, to);
  return true;
}

SEXP Csetsubset(SEXP x, SEXP y) {
  im_require_integer(x, "x", false);
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  return ScalarLogical(im_relation((aa_operand){x, "`x`"}, (aa_operand){y, "`y`"}, range ? &d : NULL, true, 1));
}

SEXP Csetcovers(SEXP x, SEXP y) {
  im_require_integer(x, "x", false);
  im_domain d = {0};
  const aa_operand rows = {x, "`x`"};
  if (!im_as_range(y, &d)) {
    return ScalarLogical(im_relation((aa_operand){y, "`y`"}, rows, NULL, true, 1));
  }
  if (d.need > (uint64_t)xlength(x)) return ScalarLogical(false);
  im_scan c = im_coverage(&d, IM_COVER, true);
  return ScalarLogical(im_run(rows, &c, 0, 1));
}

static bool im_overlap(SEXP x, SEXP y) {
  im_require_integer(x, "x", false);
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  return im_relation((aa_operand){x, "`x`"}, (aa_operand){y, "`y`"}, range ? &d : NULL, false, 1);
}

SEXP Csetoverlaps(SEXP x, SEXP y) {
  return ScalarLogical(im_overlap(x, y));
}

SEXP Csetdisjoint(SEXP x, SEXP y) {
  return ScalarLogical(!im_overlap(x, y));
}

SEXP Csetequal_int(SEXP x, SEXP y) {
  im_require_integer(x, "x", false);
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  aa_operand rows = {x, "`x`"};
  if (!range) {
    aa_operand keys = {y, "`y`"};
    if (xlength(x) < xlength(y)) {
      rows = keys;
      keys = (aa_operand){x, "`x`"};
    }
    d = im_prepare(keys);
  }
  const R_xlen_t n = xlength(rows.value);
  if (n == 0 || d.need == 0) return ScalarLogical(n == 0 && d.need == 0);
  if ((uint64_t)n < d.need) return ScalarLogical(false);
  im_scan c = im_coverage(&d, IM_EQUAL, true);
  if (!im_run(rows, &c, 0, 1) || c.first) return ScalarLogical(false);
  c.mode = IM_WITNESS;
  return ScalarLogical(!im_run(rows, &c, c.progress, 1));
}

SEXP Csetrows(SEXP x, SEXP y, SEXP Count, SEXP Inside) {
  im_require_integer(x, "x", false);
  const bool count = asLogical(Count);
  const bool want = asLogical(Inside);
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  const R_xlen_t n = xlength(x);
  if (n == 0) return ScalarInteger(0);
  if (!range && xlength(y) == 0) return ScalarLength(want ? 0 : (count ? n : 1));
  if (!range) d = im_prepare((aa_operand){y, "`y`"});
  im_scan c = {.d = &d, .mode = count ? IM_COUNT : IM_POSITION, .want = want};
  im_run((aa_operand){x, "`x`"}, &c, 0, 1);
  return ScalarLength(count ? (want ? c.inside : n - c.inside) : c.first);
}

static bool im_seen(const im_scan * c, uint64_t slot) {
  if (c->d->slots <= 64) return (c->small_seen & im_bit(slot)) != 0;
  if (c->bytes) return c->bytes[slot - 1] != 0;
  return c->seen && (c->seen[(slot - 1) >> 6] & im_bit(slot)) != 0;
}

static SEXP im_result_vector(SEXPTYPE type, uint64_t n, const char * label) {
  const size_t width = type == REALSXP ? sizeof(double) : sizeof(int);
  const uint64_t limit = SIZE_MAX / width < R_XLEN_T_MAX ? SIZE_MAX / width : R_XLEN_T_MAX;
  if (n > limit) {
    error("%s required a result of length %llu, but the maximum '%s' result length on this platform is %llu.",
          label, (unsigned long long)n, type2char(type), (unsigned long long)limit);
  }
  return allocVector(type, (R_xlen_t)n);
}

// Output order comes from the descriptor or the first occurrence in y.
// Reuse the marks to suppress duplicate missing keys while emitting them.
static SEXP im_missing(aa_operand y, im_scan * c, bool range) {
  const im_domain * d = c->d;
  const uint64_t found = d->slots <= 64 ? c->found : im_found(c);
  const uint64_t missing = d->need - found;
  SEXP ans = PROTECT(im_result_vector(INTSXP, missing, y.label));
  if (missing == 0) {
    UNPROTECT(1);
    return ans;
  }
  int * out = INTEGER(ans);
  if (range) {
    for (uint64_t j = 0; j < d->need; ++j) {
      if (j && j % IM_WINDOW == 0) R_CheckUserInterrupt();
      const uint64_t u = d->direction > 0 ? j : d->last - j;
      if (!im_seen(c, u + 1)) *out++ = (int)((int64_t)d->lo + (int64_t)u);
    }
  } else if (!c->seen && !c->bytes && d->slots > 64 && d->direction) {
    // A verified sequence with no observations has no duplicates.
    im_input in;
    im_open(&in, y);
    for (R_xlen_t at = 0, got; at < in.n; at += got) {
      const int * p = im_region(&in, at, &got);
      memcpy(out + at, p, (size_t)got * sizeof(*out));
    }
  } else {
    if (!c->seen && !c->bytes && d->slots > 64) {
      im_allocate_marks(c);
    }
    const im_slots_fn slots = im_slot_kernel(d);
    uint64_t ids[IM_REGION];
    im_input in;
    im_open(&in, y);
    const int * end = out + missing;
    for (R_xlen_t at = 0, got; at < in.n && out < end; at += got) {
      const int * p = im_block(&in, at, IM_REGION, &got);
      slots(d, p, got, ids);
      for (R_xlen_t j = 0; j < got && out < end; ++j) {
        const uint64_t slot = ids[j];
        if (!im_seen(c, slot)) {
          *out++ = p[j];
          if (d->slots <= 64) c->small_seen |= im_bit(slot);
          else if (c->bytes) im_claim_byte(c, slot);
          else im_claim_word(c, slot);
        }
      }
    }
  }
  UNPROTECT(1);
  return ans;
}

static SEXP im_pair(const char * a, const char * b, const char * third) {
  const int n = third ? 3 : 2;
  SEXP ans = PROTECT(allocVector(VECSXP, n));
  SEXP names = PROTECT(allocVector(STRSXP, n));
  SET_STRING_ELT(names, 0, mkChar(a));
  SET_STRING_ELT(names, 1, mkChar(b));
  if (third) SET_STRING_ELT(names, 2, mkChar(third));
  setAttrib(ans, R_NamesSymbol, names);
  UNPROTECT(2);
  return ans;
}

SEXP Csetcheck(SEXP x, SEXP y, SEXP Diagnose) {
  im_require_integer(x, "x", false);
  const aa_operand rows = {x, "`x`"};
  const aa_operand keys = {y, "`y`"};
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  if (!range) d = im_prepare(keys);
  const R_xlen_t n = xlength(x);
  const bool diagnose = asLogical(Diagnose);
  im_scan c = im_coverage(&d, diagnose ? IM_CHECK : IM_COVER, n > 0);
  if (n && d.need) im_run(rows, &c, 0, 1);
  if (diagnose && c.progress < n) {
    if (d.need == 0) {
      c.outside = n;
      c.first = 1;
    } else {
      c.mode = IM_DIAGNOSE;
      im_run(rows, &c, c.progress, 1);
      c.outside += n - c.progress - c.inside;
    }
  }
  if (d.slots <= 64) {
    for (uint64_t bits = c.small_seen; bits; bits &= bits - 1) ++c.found;
  }
  if (!diagnose) return im_missing(keys, &c, range);
  SEXP ans = PROTECT(im_pair("n_outside", "first_outside", "missing"));
  SET_VECTOR_ELT(ans, 0, ScalarLength(c.outside));
  SET_VECTOR_ELT(ans, 1, ScalarLength(c.first));
  SET_VECTOR_ELT(ans, 2, im_missing(keys, &c, range));
  UNPROTECT(1);
  return ans;
}

static R_xlen_t * im_ranks(aa_operand y, const im_domain * d) {
  if (d->direction || (d->kind >= IM_ONE && d->kind <= IM_FOUR)) {
    return NULL;
  }
  if (d->need == 0) return NULL; // # nocov
  R_xlen_t * rank = im_alloc(d->slots, sizeof(*rank), true, y.label);
  R_xlen_t seen = 0;
  const im_slots_fn slots = im_slot_kernel(d);
  uint64_t ids[IM_REGION];
  im_input in;
  im_open(&in, y);
  for (R_xlen_t at = 0, got; at < in.n && (uint64_t)seen < d->need; at += got) {
    const int * p = im_block(&in, at, IM_REGION, &got);
    slots(d, p, got, ids);
    for (R_xlen_t j = 0; j < got; ++j) {
      R_xlen_t * id = rank + ids[j] - 1;
      if (*id == 0) *id = ++seen;
    }
  }
  return rank;
}

SEXP Csetcounts(SEXP x, SEXP y) {
  im_require_integer(x, "x", false);
  const aa_operand rows = {x, "`x`"};
  const aa_operand keys = {y, "`y`"};
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  if (!range) d = im_prepare(keys);
  const R_xlen_t n = xlength(x);
  im_scan c = {.d = &d, .mode = IM_TALLY};
  SEXP ans = PROTECT(im_pair("counts", "n_outside", NULL));
  if (n <= INT_MAX || d.need == 0) {
    SEXP counts = PROTECT(im_result_vector(INTSXP, d.need, keys.label));
    SET_VECTOR_ELT(ans, 0, counts);
    c.int_counts = INTEGER(counts);
    if (d.need) memset(c.int_counts, 0, (size_t)d.need * sizeof(*c.int_counts));
    if (n && d.need) {
      c.rank = im_ranks(keys, &d);
      im_run(rows, &c, 0, 1);
    } else {
      c.outside = n;
    }
  } else {
    c.rank = im_ranks(keys, &d);
    c.counts = im_alloc(d.need, sizeof(*c.counts), true, keys.label);
    im_run(rows, &c, 0, 1);
    bool wide = false;
    for (uint64_t i = 0; i < d.need; ++i) wide |= c.counts[i] > INT_MAX;
    SEXP counts = PROTECT(im_result_vector(wide ? REALSXP : INTSXP, d.need, keys.label));
    SET_VECTOR_ELT(ans, 0, counts);
    if (wide) {
      double * out = REAL(counts);
      for (uint64_t i = 0; i < d.need; ++i) out[i] = (double)c.counts[i];
    } else {
      int * out = INTEGER(counts);
      for (uint64_t i = 0; i < d.need; ++i) out[i] = (int)c.counts[i];
    }
  }
  SET_VECTOR_ELT(ans, 1, ScalarLength(c.outside));
  UNPROTECT(2);
  return ans;
}

static R_xlen_t im_duplicate(aa_operand x, int k, const char * limit_label) {
  const R_xlen_t n = xlength(x.value);
  // A large limit with few rows uses workspace proportional to observed keys.
  const bool packed = (uint64_t)k <= 8 * (uint64_t)n;
  im_scan c = {0};
  im_domain h = {.label = x.label};
  if (packed && k) {
    c.seen = im_alloc(((uint64_t)k + 63) / 64, sizeof(*c.seen), true, limit_label);
  }
  im_input in;
  im_open(&in, x);
  for (R_xlen_t at = 0, got; at < n; at += got) {
    const int * p = im_region(&in, at, &got);
    for (R_xlen_t j = 0; j < got; ++j) {
      const int v = p[j];
      if (v <= 0 || v > k || !(packed ? im_claim_word(&c, (uint64_t)v) : im_hash_add(&h, v))) {
        return at + j + 1;
      }
    }
  }
  return 0;
}

SEXP Cfirst_duplicate_or_invalid(SEXP x, SEXP k) {
  im_require_integer(x, "x", false);
  return ScalarLength(im_duplicate((aa_operand){x, "`x`"}, im_whole(k, "k", 0), "`k`"));
}

SEXP Cis_permutation(SEXP x) {
  im_require_integer(x, "x", false);
  const R_xlen_t n = xlength(x);
  return ScalarLogical(n <= INT_MAX && im_duplicate((aa_operand){x, "`x`"}, (int)n, "`x`") == 0);
}

typedef struct {
  const im_domain * d;
  const im_domain * g;
  const R_xlen_t * rank;
  im_slots_fn xslots;
  im_slots_fn gslots;
  im_input rows;
  im_input groups;
  uint64_t xids[IM_REGION];
  uint64_t gids[IM_REGION];
} im_group_input;

static R_xlen_t im_group_block(im_group_input * in, R_xlen_t at, bool read_rows) {
  R_xlen_t got;
  const int * gp = im_block(&in->groups, at, IM_REGION, &got);
  if (read_rows) {
    const int * xp = im_block(&in->rows, at, got, &got);
    in->xslots(in->d, xp, got, in->xids);
  }
  in->gslots(in->g, gp, got, in->gids);
  for (R_xlen_t j = 0; j < got; ++j) {
    in->gids[j] = im_rank(in->g, in->rank, in->gids[j]);
  }
  return got;
}

static void im_groups_small(im_group_input * in, bool equal, int * ans) {
  const uint64_t n = in->g->need;
  uint64_t * seen = im_alloc(n, sizeof(*seen), true, in->g->label);
  unsigned char * outsider = equal ? im_alloc(n, sizeof(*outsider), true, in->g->label) : NULL;
  for (R_xlen_t at = 0, got; at < in->rows.n; at += got) {
    got = im_group_block(in, at, true);
    for (R_xlen_t j = 0; j < got; ++j) {
      const uint64_t g = in->gids[j], slot = in->xids[j];
      seen[g] |= im_bit(slot);
      if (outsider && !slot) outsider[g] = 1;
    }
  }
  const uint64_t goal = im_goal(in->d);
  for (uint64_t i = 0; i < n; ++i) {
    ans[i] = seen[i] == goal && (!outsider || !outsider[i]);
  }
}

// Bucket observed rows by group, storing their membership slots. Each group
// reuses the same seen vector, clearing only the slots it touched. This uses
// space proportional to the rows plus one domain, even for interleaved groups.
static void im_groups_large(im_group_input * in, bool equal, int * ans) {
  const im_domain * d = in->d;
  const R_xlen_t ngroups = (R_xlen_t)in->g->need;
  R_xlen_t * end = im_alloc(ngroups, sizeof(*end), true, in->g->label);
  R_xlen_t * next = im_alloc(ngroups, sizeof(*next), false, in->g->label);
  for (R_xlen_t at = 0, got; at < in->groups.n; at += got) {
    got = im_group_block(in, at, false);
    for (R_xlen_t j = 0; j < got; ++j) ++end[in->gids[j]];
  }
  R_xlen_t total = 0;
  for (R_xlen_t i = 0; i < ngroups; ++i) {
    const R_xlen_t size = end[i];
    next[i] = total;
    ans[i] = (uint64_t)size >= d->need;
    if (ans[i]) total += size;
    end[i] = total;
  }
  if (total == 0) return;
  uint64_t * slots = im_alloc(total, sizeof(*slots), false, "The combination of `x` and `group`");
  for (R_xlen_t at = 0, got; at < in->rows.n; at += got) {
    got = im_group_block(in, at, true);
    for (R_xlen_t j = 0; j < got; ++j) {
      const R_xlen_t i = (R_xlen_t)in->gids[j];
      if (ans[i]) slots[next[i]++] = in->xids[j];
    }
  }
  im_scan c = im_coverage(d, IM_COVER, true);
  for (R_xlen_t i = 0, start = 0; i < ngroups; start = end[i++]) {
    if (i && i % IM_REGION == 0) R_CheckUserInterrupt();
    c.found = 0;
    bool outsider = false;
    R_xlen_t j = start;
    for (; j < end[i]; ++j) {
      const uint64_t slot = slots[j];
      if (!slot && equal) {
        outsider = true;
        break;
      }
      if (slot && c.found < d->need) {
        c.found += c.bytes ? im_claim_byte(&c, slot) : im_claim_word(&c, slot);
        if (c.found == d->need && !equal) {
          ++j;
          break;
        }
      }
    }
    ans[i] = !outsider && c.found == d->need;
    for (R_xlen_t k = start; k < j; ++k) {
      const uint64_t slot = slots[k];
      if (slot) {
        if (c.bytes) c.bytes[slot - 1] = 0;
        else c.seen[(slot - 1) >> 6] = 0;
      }
    }
  }
}

SEXP Cset_by(SEXP x, SEXP group, SEXP y, SEXP Equal) {
  im_require_integer(x, "x", false);
  im_require_integer(group, "group", false);
  if (xlength(group) != xlength(x)) {
    error("`group` had length %lld and `x` had length %lld, but they must have the same length.",
          (long long)xlength(group), (long long)xlength(x));
  }
  const aa_operand groups = {group, "`group`"};
  im_domain d = {0};
  const bool range = im_as_range(y, &d);
  if (!range) d = im_prepare((aa_operand){y, "`y`"});
  const bool equal = asLogical(Equal);
  const im_domain g = im_prepare(groups);
  SEXP ans = PROTECT(im_result_vector(LGLSXP, g.need, groups.label));
  int * out = LOGICAL(ans);
  if (d.need == 0 || d.need > (uint64_t)xlength(x)) {
    for (uint64_t i = 0; i < g.need; ++i) out[i] = d.need == 0 && !equal;
  } else {
    im_group_input in;
    in.d = &d;
    in.g = &g;
    in.rank = im_ranks(groups, &g);
    in.xslots = im_slot_kernel(&d);
    in.gslots = im_slot_kernel(&g);
    im_open(&in.rows, (aa_operand){x, "`x`"});
    im_open(&in.groups, groups);
    if (d.slots <= 64) im_groups_small(&in, equal, out);
    else im_groups_large(&in, equal, out);
  }
  UNPROTECT(1);
  return ans;
}
