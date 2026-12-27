/* uhs.h - UHS runtime ABI. C99, no deps beyond libc.
   Included by generated C code. See LOG.md for the design. */
#ifndef UHS_H
#define UHS_H

#if !defined(_WIN32) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L
#endif
#if !defined(_WIN32) && !defined(_XOPEN_SOURCE)
#define _XOPEN_SOURCE 700
#endif

#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <limits.h>

#if INTPTR_MAX == INT64_MAX
#define UHS_64 1
#else
#define UHS_64 0
#endif

typedef uintptr_t W;
typedef W *Wp;
struct UhsRT;

/* ---- value encoding ----
   bit0 == 0 : pointer to a heap node (or static info ptr / static node)
   bit0 == 1 : immediate
       Int:  (i << 2) | 1        (small signed values; larger Ints boxed)
       Char: (c << 2) | 3        (c = unicode codepoint)
   0 (NULL) is a hole; GC skips it.

   Large Int values live in TAG_INT nodes, so arithmetic is full int64_t
   with two's-complement wrapping rather than silently truncating at the
   immediate tag width. */
#define UHS_MKINT(i)  ((((W)(uint64_t)(int64_t)(i)) << 2) | 1)
#define UHS_MKCHAR(c) ((((W)(uint32_t)(c)) << 2) | 3)
#define UHS_CHARVAL(w) ((uint32_t)((w) >> 2))
#define UHS_ISPTR(w)  (((w) & 1) == 0)
#define UHS_ISIMM(w)  (((w) & 1) != 0)

/* Decode an immediate Int without implementation-defined signed shifts. */
static int64_t uhs_imm_int(W w) {
  uint64_t u = ((uint64_t)w) >> 2;
  uint64_t sign = (uint64_t)1 << (sizeof(W) * CHAR_BIT - 3);
  if (u & sign) return (int64_t)(u - sign) - (int64_t)sign;
  return (int64_t)u;
}
#define UHS_INTVAL(w) uhs_imm_int(w)

/* Node headers are stored as W. Read the word and convert it back to the
   info pointer, never access the word through a UhsInfo ** lvalue. */
typedef struct UhsInfo UhsInfo;
UhsInfo *uhs_info_at(const W *node);

/* ---- info table ---- */
enum {
  TAG_INT    = 32759,
  TAG_DOUBLE = 32760,
  TAG_BUFFER = 32761,
  TAG_QUEUE  = 32762,
  TAG_THUNK = 32763,
  TAG_BH    = 32764,
  TAG_PAP   = 32765,
  TAG_IND   = 32766,
  TAG_FUN   = 32767
};
#define UHS_MAX_CON_TAG (TAG_INT - 1)

typedef void (*UhsEntry)(struct UhsRT *rt);
typedef void (*UhsCont)(struct UhsRT *rt);

struct UhsInfo {
  W entry;             /* function entry, or strict-field bitmap for data */
  uint16_t tag;        /* global constructor ID or reserved TAG_* */
  uint8_t  size;       /* payload size in words, excluding info ptr */
  uint16_t arity;      /* FUN: #args; PAP: #args held; CON: #fields */
  const char *name;    /* for profiling / error messages */
};

/* frame descriptor: for GC. Bitmap bit k => Sp[k] is a pointer.
   Spilled frame layout: [RET][w0][w1]...[w_{n-1}] (RET higher address).
   bitmap bit k describes w_k. */
typedef struct UhsFD {
  uint32_t nspills;
  uint32_t bitmap;
} UhsFD;

/* ---- runtime state ----
   ABI v2 (see LOG.md):
   - Known calls pass args in ar[] (or ar2[] for PAP merge); entries read
     them from rt->arp. ar, ar2 are GC roots (updated on move).
   - Case/eval continuations are the only RET words on the stack.
     Frame layout (grows down): [RET][slot k-1] ... [slot 0] with RET at
     the TOP (highest address). GC walks down from spBase using FDs.
   - Dispatching to a thunk entry never touches the case frame; thunk
     entries push a 0-spill RET frame and the RET body re-reads the
     (now evaluated) scrutinee. */
#define UHS_MAX_AR 128

/* Scoped roots let direct C entries keep C locals safe across a moving GC. */
typedef struct UhsRoot {
  W *slot;
  struct UhsRoot *next;
} UhsRoot;

typedef struct UhsFrame {
  struct UhsFrame *next;
  W *slots;
  size_t count;
} UhsFrame;

typedef struct UhsFoldStep {
  const W *closure;
  uint64_t (*apply)(struct UhsRT *, uint64_t, uint64_t);
  int item_first;
} UhsFoldStep;

typedef struct UhsByteMap {
  const W *closure;
  uint64_t (*apply)(struct UhsRT *, uint64_t);
  int predicate;
} UhsByteMap;

typedef struct UhsRT {
  W *hp;            /* allocation pointer (bump, in from-space) */
  W *hpLim;         /* end of from-space */
  W *node;          /* closure being entered (GC-updated) */
  W  val;           /* last eval result (GC-updated) */
  W  ar[UHS_MAX_AR];    /* arg registers (GC roots) */
  W  ar2[UHS_MAX_AR];   /* merge regs for PAP application (GC roots) */
  W *arp;           /* which array the current entry reads args from */
  UhsRoot *roots;   /* direct-C scoped roots, innermost first */
  UhsFrame *frames; /* one contiguous root range per generated entry */
  UhsFrame pending; /* rooted continuation slots for strict binary thunks */
  size_t pending_cap;
  int tail_call;    /* 1: generic apply, >1: saturated FUN with args in ar */
  W tail_fn;
  W tail_arg;
  W *sp;            /* Haskell stack pointer (grows down) */
  W *spBase;        /* high end of stack (first frame's RET) */
  W *spLim;         /* low end; below => grow stack */
  W *from, *to;     /* GC spaces */
  size_t heapW;     /* size of one space, in words */
  size_t alloced;   /* words allocated total (stats) */
  struct UhsStatics *statics; /* registered static CAF cells */
  const unsigned char *force_last; /* generated entry demands final argument first */
  size_t force_last_count;
  struct UhsTrap *trap; /* synchronous exception boundary for this scheduler step */
} UhsRT;

/* Generated entries share one calling convention. Slot 0 starts empty;
   captures and arguments follow. Copy them before any allocating operation,
   then keep the whole frame visible to the collector until the return. */
#define UHS_INFO(id,kind,caps,args) \
  static UhsInfo i##id = {id,kind,caps,args,"closure"}
#define UHS_STATIC(id,kind,args) \
  UHS_INFO(id,kind,0,args); static W c##id[2] = {(W)&i##id,0}
#define UHS_ENTRY(id) static W e##id(UhsRT *rt, W node, int argc, W *argv)
#define UHS_FRAME(slots,caps,args) \
  W t[slots] = {0}; \
  UhsFrame frame = {rt->frames,t,slots}; \
  rt->frames = &frame; (void)argc; \
  if (caps) memcpy(t+1, ((W *)node)+1, (caps)*sizeof(W)); \
  if (args) memcpy(t+1+(caps), argv, (args)*sizeof(W))
#define UHS_RETURN(slot) do { rt->frames = frame.next; return t[slot]; } while (0)
#define UHS_RECUR(first,n) do { \
  memcpy(t+(first),rt->ar,(n)*sizeof(W)); \
  memset(t+(first)+(n),0,sizeof t-((first)+(n))*sizeof(W)); \
  goto recur; \
} while (0)
typedef W (*UhsCode)(UhsRT *, W, int, W *);

/* The emitter supplies uhs_invoke and main; the runtime supplies these. */
void uhs_die(const char *msg);
void uhs_gc(UhsRT *rt);
W    uhs_alloc(UhsRT *rt, size_t n);       /* GC-checking bump alloc */
W    uhs_mk_cons(UhsRT *rt, W h, W t);      /* for runtime C helpers */
W    uhs_mk_int(UhsRT *rt, int64_t i);
int  uhs_is_int_value(W v);          /* v must already be evaluated */
int64_t uhs_int_value(W v);          /* v must already be evaluated */
W    uhs_mk_string(UhsRT *rt, const char *s);
W    uhs_mk_chars(UhsRT *rt, const uint32_t *s, size_t count);
W    uhs_prepend_string(UhsRT *rt, const char *s, W tail);
W    uhs_prepend_chars(UhsRT *rt, const uint32_t *s, size_t count, W tail);
int  uhs_cmp_string(UhsRT *rt, W xs, const char *s, int prefix);
int  uhs_cmp_chars(UhsRT *rt, W xs, const uint32_t *s, size_t count, int prefix);
W    uhs_bool(int value);
W    uhs_mk_char(UhsRT *rt, uint32_t c);
W    uhs_mk_double(UhsRT *rt, double d);
W    uhs_mk_float(UhsRT *rt, float f);
double uhs_double_val(W v);
W    uhs_mk_nil(UhsRT *rt);
W    uhs_builtin_unit(void);
W    uhs_copy_cstring(UhsRT *rt, const char *text);
const char *uhs_cstring_data(W value);
/* Re-enter the running RTS on its owning thread with a scoped handle. */
int uhs_callback_string(int handle, const char *utf8);

/* Direct-C eval/apply interface.  Generated entry labels start at 1000;
   labels 1..999 are reserved for the builtin closures in rt.c. */
W    uhs_eval(UhsRT *rt, W v);
W    uhs_apply(UhsRT *rt, W fn, W arg);
W    uhs_apply_many(UhsRT *rt, W fn, int argc, int tail); /* args in ar */
W    uhs_defer(UhsRT *rt, W fn, W x, W y); /* y == 0: unary */
W    uhs_call_known(UhsRT *rt, W fn, int argc); /* saturated, args in ar */
W    uhs_perform_io(UhsRT *rt, W action);
W    uhs_builtin(const char *name); /* static builtin closure/value, 0 if unknown */
W    uhs_invoke(UhsRT *rt, int label, W node, int argc, W *argv);

/* The slot belongs to the caller's frame. A tag survives collection;
   reload the node from the frame before reading a field. */
static inline int uhs_match_tag(UhsRT *rt, W *slot) {
  W v = uhs_eval(rt,*slot);
  *slot = v;
  return UHS_ISIMM(v) ? -1 : (int)uhs_info_at((W *)v)->tag;
}

static inline int uhs_expect_bool(UhsRT *rt, W v) {
  v = uhs_eval(rt,v);
  if (v && UHS_ISPTR(v)) {
    unsigned tag = uhs_info_at((W *)v)->tag;
    if (tag == 4 || tag == 5) return tag == 5;
  }
  uhs_die("expected Bool");
  return 0;
}

/* x and y are rooted slots, not expressions. Two immediates with matching
   tags are either Ints or Chars. A Unicode scalar fits in the nonnegative
   range of the same signed payload, including on 32-bit targets. */
static inline int uhs_compare_test(UhsRT *rt, W fn, W x, W y) {
  rt->ar[0] = x;
  rt->ar[1] = y;
  return uhs_expect_bool(rt,uhs_call_known(rt,fn,2));
}
#define UHS_TEST(op,fn,x,y) \
  (UHS_ISIMM(x) && ((x)&3)==((y)&3) ? (UHS_INTVAL(x) op UHS_INTVAL(y)) : \
    uhs_compare_test(rt,(W)uhs_fun_##fn,(x),(y)))

/* Enter only the intermediate pairs. Each eval roots its input and the
   selected field is read after any collection. The last field stays lazy. */
static inline W uhs_project(UhsRT *rt, W v, const char *path) {
  for (; *path; ++path) {
    v = uhs_eval(rt,v);
    if (!v || UHS_ISIMM(v)) uhs_die("fst/snd: expected pair");
    UhsInfo *info = uhs_info_at((W *)v);
    if (info->tag > UHS_MAX_CON_TAG || info->tag == TAG_DOUBLE || info->size < 2)
      uhs_die("fst/snd: expected pair");
    v = ((W *)v)[*path == '1' ? 1 : 2];
  }
  return v;
}

/* Unboxed workers compute in uint64_t. Use the same conversion as the
   interpreter primitives, including when the runtime is linked separately. */
static inline int64_t uhs_bits_to_i64(uint64_t u) {
  int64_t i;
  memcpy(&i, &u, sizeof i);
  return i;
}

static inline uint64_t uhs_extreme(uint64_t a, uint64_t b, int largest) {
  return (uhs_bits_to_i64(a) <= uhs_bits_to_i64(b)) == largest ? b : a;
}

/* Exact Integer fast path. Failure asks the caller to retry in the full
   limb representation. No overflowing signed expression is evaluated. */
static inline int uhs_zadd64(int64_t x, int64_t y, int64_t *out) {
  int64_t z = uhs_bits_to_i64((uint64_t)x + (uint64_t)y);
  if ((x < 0) == (y < 0) && (x < 0) != (z < 0)) return 0;
  *out = z;
  return 1;
}
static inline int uhs_zsub64(int64_t x, int64_t y, int64_t *out) {
  int64_t z = uhs_bits_to_i64((uint64_t)x - (uint64_t)y);
  if ((x < 0) != (y < 0) && (x < 0) != (z < 0)) return 0;
  *out = z;
  return 1;
}
static inline int uhs_zmul64(int64_t x, int64_t y, int64_t *out) {
#if defined(__GNUC__) && (__GNUC__ >= 5) || defined(__clang__)
  return !__builtin_mul_overflow(x,y,out);
#else
  uint64_t a = x < 0 ? 0-(uint64_t)x : (uint64_t)x;
  uint64_t b = y < 0 ? 0-(uint64_t)y : (uint64_t)y;
  uint64_t limit = (uint64_t)INT64_MAX + ((x < 0) != (y < 0));
  if (b && a > limit/b) return 0;
  *out = x*y;
  return 1;
#endif
}

/* The compiler proves m > 0. A signed remainder needs at most one
   correction and the divisor remains visible for constant strength reduction. */
static inline uint64_t uhs_mod_positive(uint64_t bits, int64_t m) {
  int64_t r = uhs_bits_to_i64(bits) % m;
  return (uint64_t)(r < 0 ? r + m : r);
}

static inline uint64_t uhs_div_positive(uint64_t bits, int64_t m) {
  int64_t x = uhs_bits_to_i64(bits);
  return (uint64_t)(x/m) - (x%m < 0);
}

/* C99 truncates towards zero. Haskell div/mod round down instead. Handle
   the one overflowing signed division before either C operator is used. */
static inline uint64_t uhs_division(int64_t x, int64_t y, int floor_div, int remainder) {
  if (!y) uhs_die("integer division by zero");
  if (y == -1) return remainder ? 0 : 0-(uint64_t)x;
  int64_t r = x % y;
  int adjust = floor_div && r != 0 && ((r < 0) != (y < 0));
  if (remainder) return (uint64_t)r + (adjust ? (uint64_t)y : 0);
  return (uint64_t)(x / y) - (uint64_t)adjust;
}

static inline uint64_t uhs_abs_bits(uint64_t bits) {
  return uhs_bits_to_i64(bits) < 0 ? 0-bits : bits;
}

/* Iterate (x,y) -> (x+d, k*y+j*x+b) by binary composition. Unsigned
   arithmetic implements the Int ring even when the signed distance wraps. */
static inline uint64_t uhs_advance(uint64_t count, uint64_t x, uint64_t y,
                                   uint64_t d, uint64_t k, uint64_t j, uint64_t b) {
  while (count) {
    if (count & 1) { y = k*y + j*x + b; x += d; }
    b = (k+1)*b + j*d;
    j *= k+1;
    k *= k;
    d += d;
    count >>= 1;
  }
  return y;
}

/* Sum a*x*x + b*x + c on the signed interval [lo,hi]. Work in unsigned
   bits after the bounds check. A wrapped count of zero means 2^64 terms.
   For k=0..n-1: sum k = t, sum k*k = t*(2*n-1)/3. Divide by two before
   multiplication; division by three is exact in the wrapping Int ring. */
static inline uint64_t uhs_sum_poly(uint64_t lo, uint64_t hi,
                                   uint64_t a, uint64_t b, uint64_t c) {
  if (uhs_bits_to_i64(lo) > uhs_bits_to_i64(hi)) return 0;
  uint64_t n = hi-lo+1;
  uint64_t t = !n ? UINT64_C(1)<<63 : (n&1) ? n*((n-1)/2) : (n/2)*(n-1);
  uint64_t squares = t*(2*n-1)*UINT64_C(0xaaaaaaaaaaaaaaab);
  return n*((a*lo+b)*lo+c) + t*(2*a*lo+b) + a*squares;
}

/* A previous iteration may have updated a shared input in place. Inspect
   completed indirections only, bounded even on a malformed cycle. */
static inline int uhs_ready_int(W v) {
  for (unsigned i = 0; i < 8 && v && UHS_ISPTR(v) && uhs_info_at((W *)v)->tag == TAG_IND; ++i)
    v = ((W *)v)[1];
  return (v & 3) == 1 || uhs_is_int_value(v);
}

static inline uint64_t uhs_force_bits(UhsRT *rt, W v) {
  if ((v & 3) == 1) return (uint64_t)UHS_INTVAL(v);
  v = uhs_eval(rt, v);
  if (!uhs_is_int_value(v)) uhs_die("expected Int");
  return (uint64_t)uhs_int_value(v);
}

static inline double uhs_force_double(UhsRT *rt, W v) {
  v = uhs_eval(rt,v);
  if (uhs_is_int_value(v)) return (double)uhs_int_value(v);
  if (!v || UHS_ISIMM(v) || uhs_info_at((W *)v)->tag != TAG_DOUBLE)
    uhs_die("expected Double");
  return uhs_double_val(v);
}

static inline int uhs_force_cint(UhsRT *rt, W v) {
  int64_t x = uhs_bits_to_i64(uhs_force_bits(rt,v));
  if (x < INT_MIN || x > INT_MAX) uhs_die("ccall argument is outside the C int range");
  return (int)x;
}

/* The emitter passes only frame slots for a known, fully lazy constructor.
   Allocate first: a collection can rewrite every slot in the field list.
   No calls are allowed between allocation and publication. */
#define UHS_PACK(dst,id,...) do { \
  W *packed_ = (W *)uhs_alloc(rt,1 + d##id.size); \
  const W fields_[] = { __VA_ARGS__ }; \
  packed_[0] = (W)&d##id; \
  memcpy(packed_+1,fields_,sizeof fields_); \
  t[dst] = (W)packed_; \
} while (0)

/* Strict fields, wide constructors and constructor PAPs use this path. */
static inline W uhs_construct(UhsRT *rt, UhsInfo *info, W *fields) {
  UhsFrame frame = {rt->frames, fields, info->size};
  W copy[info->size ? info->size : 1];
  W *node;
  rt->frames = &frame;
  if (info->entry) {
    /* Forcing a field may itself reuse all the argument registers. */
    memcpy(copy, fields, info->size * sizeof(W));
    frame.slots = fields = copy;
    /* Wide constructors carry a static, byte-per-field strictness map;
       never shift a machine word by its width or more. */
    const char *wide = info->size > 32 ? (const char *)info->entry : NULL;
    for (size_t i = 0; i < info->size; ++i)
      if (wide ? wide[i] == '1' : (info->entry >> i) & 1) fields[i] = uhs_eval(rt, fields[i]);
  }
  node = (W *)uhs_alloc(rt, 1 + info->size);
  node[0] = (W)info;
  memcpy(node + 1, fields, info->size * sizeof(W));
  rt->frames = frame.next;
  return (W)node;
}

/* Recursive let groups allocate every cell before installing the captures.
   The collector must never follow uninitialized slots between allocations. */
static inline W uhs_closure(UhsRT *rt, UhsInfo *info) {
  W *p = (W *)uhs_alloc(rt,1 + info->size);
  p[0] = (W)info;
  memset(p+1,0,info->size * sizeof(W));
  return (W)p;
}

void uhs_stack_check(UhsRT *rt, size_t need);
void uhs_init(UhsRT *rt);
void uhs_register_static(W *cell);
void uhs_register_fold_steps(const UhsFoldStep *steps);
void uhs_register_byte_maps(const UhsByteMap *maps);
int  uhs_main(int argc, char **argv, UhsRT *rt);

/* IO prims (used by generated base library) */
void uhs_print_int(int64_t i);
void uhs_print_double(double d);
void uhs_print_char(uint32_t c);
void uhs_print_str(const char *s);   /* NUL-terminated, for diagnostics */
int64_t uhs_read_char(void);         /* UTF-8 input, -1 on EOF */
void uhs_exit(int code);
int  uhs_argc_(void);
const char *uhs_argv_(int i);
void uhs_write_string(const char *s, size_t n); /* to stdout */

#endif /* UHS_H */
