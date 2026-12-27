/* rt.c - UHS runtime: heap, Cheney copying GC, stack, primitives, IO.
   C99, portable. See LOG.md for the ABI contract with generated code. */
#ifndef UHS_H
#include "uhs.h"
#endif
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <float.h>
#include <limits.h>
#include <errno.h>
#include <math.h>
#include <setjmp.h>
#ifndef UHS_CHAR_TABLES
#include "unicode.h"
#endif
#ifdef _WIN32
#include <io.h>
#include <fcntl.h>
#endif

/* Standalone programs opt in only when they import host OS modules. The
   reusable runtime object must support every subsequently linked module. */
#if !defined(UHS_STANDALONE) && (defined(_WIN32) || defined(__unix__) || defined(__APPLE__))
#define UHS_WITH_PLATFORM 1
#endif

/* ---------------- heap & GC ---------------- */

UhsInfo *uhs_info_at(const W *node) {
  return (UhsInfo *)node[0];
}

static W *uhs_from, *uhs_to;
#ifndef UHS_HEAP_WORDS
#define UHS_HEAP_WORDS (1u << 18)
#endif
static size_t uhs_heapW = UHS_HEAP_WORDS;
#ifndef UHS_LARGE_SPACE
#define UHS_LARGE_SPACE ((64u << 20) / sizeof(W))
#endif
static size_t uhs_stackW = 1 << 16;     /* words */
static size_t uhs_gc_count = 0;

/* Compile the runtime with -DUHS_STATS to measure allocation separately
   from timings. The ordinary runtime has no per-allocation counters. */
#ifdef UHS_STATS
static uint64_t uhs_cells, uhs_words, uhs_limb_requests, uhs_limb_mallocs, uhs_reservations;
static size_t uhs_max_live;
static uint64_t uhs_copied;
static void uhs_stats(void) {
  fprintf(stderr,"UHS cells=%llu bytes=%llu collections=%zu space_bytes=%zu limb_requests=%llu limb_mallocs=%llu max_live_bytes=%zu copied_bytes=%llu reservations=%llu\n",
    (unsigned long long)uhs_cells,(unsigned long long)(uhs_words*sizeof(W)),
    uhs_gc_count,uhs_heapW*sizeof(W),(unsigned long long)uhs_limb_requests,
    (unsigned long long)uhs_limb_mallocs,uhs_max_live*sizeof(W),
    (unsigned long long)(uhs_copied*sizeof(W)),(unsigned long long)uhs_reservations);
}
#endif

/* Foreign storage has stable addresses. The collector traces handles, not
   bytes, and frees a block only when its last interior pointer is dead. */
typedef struct UhsBlock {
  struct UhsBlock *next;
  size_t size;
  int live;
  unsigned char data[];
} UhsBlock;
static UhsBlock *uhs_blocks;
static UhsInfo uhs_info_buffer = {0,TAG_BUFFER,2,0,"Ptr"};
/* Packed views trace the full owner, then cache logical count, byte offset
   and byte length. Slicing the input once per token must not copy its tail. */
static UhsInfo uhs_info_text = {0,TAG_BUFFER,4,0,"Text"};
static UhsInfo uhs_info_bytes = {0,TAG_BUFFER,4,0,"ByteString"};
static UhsInfo uhs_info_integer = {0,TAG_BUFFER,2,0,"Integer"};
static UhsInfo uhs_info_queue = {0,TAG_QUEUE,2,0,"queue"};
static UhsInfo uhs_info_ref = {0,TAG_QUEUE,1,0,"IORef"};

/* A movable Handle refers to a stable C stream. Closing a Handle invalidates
   every alias. Unreachable handles are finalized after the copying scan. */
typedef struct UhsStream {
  struct UhsStream *next;
  FILE *file;
  int read, write, binary, live, deferred;
} UhsStream;
static UhsStream *uhs_streams;
#ifdef UHS_WITH_PLATFORM
typedef struct UhsChild {
  struct UhsChild *next;
  uintptr_t process;
  FILE *pipes[3];
  int live, done, status;
} UhsChild;
static UhsChild *uhs_children;
static UhsInfo uhs_info_child = {0,TAG_QUEUE,1,0,"ProcessHandle"};
static int uhs_release_child(UhsChild *child);
static W uhs_platform_io(UhsRT *rt, int op, W *a, W *b, W *c);
#endif
static UhsStream uhs_std[3];
static UhsInfo uhs_info_handle = {0,TAG_QUEUE,1,0,"Handle"};
static W uhs_standard[3][2] = {
  {(W)&uhs_info_handle,(W)&uhs_std[0]}, {(W)&uhs_info_handle,(W)&uhs_std[1]},
  {(W)&uhs_info_handle,(W)&uhs_std[2]}
};
static UhsInfo uhs_info_exception = {0,TAG_QUEUE,2,0,"IOError"};
/* A typed exception carries the defining type key, lazy (show,display)
   strings and the original payload. All three are ordinary traced values. */
static UhsInfo uhs_info_typed = {0,TAG_QUEUE,3,0,"SomeException"};
static UhsInfo uhs_info_failure = {0,TAG_QUEUE,1,0,"raised exception"};
enum { IO_OTHER, IO_USER, IO_MISSING, IO_PERMISSION, IO_EOF };

struct UhsStatics {
  W *cell;
  struct UhsStatics *next;
};
static struct UhsStatics *uhs_statics_list;
/* Like generated CAFs, these entry addresses belong to the linked module.
   No moving values or per-invocation state live in this table. */
static const UhsFoldStep *uhs_fold_steps;
static const UhsByteMap *uhs_byte_maps;

void uhs_register_fold_steps(const UhsFoldStep *steps) {
  uhs_fold_steps = steps;
}

void uhs_register_byte_maps(const UhsByteMap *maps) {
  uhs_byte_maps = maps;
}

typedef struct UhsCallback {
  struct UhsCallback *next;
  UhsRT *rt;
  int id;
  W fn;
} UhsCallback;
static UhsCallback *uhs_callbacks;
static int uhs_callback_id;

static int uhs_in_heap(W *p) {
  /* Static nodes are not part of the heap array. Comparing unrelated C
     pointers with < or >= is undefined; compare byte addresses instead. */
  return (W)p - (W)uhs_from < uhs_heapW * sizeof(W);
}

static UhsInfo uhs_info_fwd = { 0, 0, 0, 0, "FWD" };
static size_t uhs_scan_hp;   /* scan frontier within to-space */

/* static infos used by the runtime itself */
UhsInfo uhs_info_ind  = { 0, TAG_IND, 1, 0, "IND" };
/* Keep one payload word so a live blackhole can become a two-word IND after
   a moving GC in its entry.  Additional thunk free variables are rooted by
   the entry before it can allocate. */
static UhsInfo uhs_info_bh = { 0, TAG_BH, 1, 0, "BH" };
static UhsInfo uhs_info_rethrow = { 0, TAG_BH, 1, 0, "exception thunk" };
static UhsInfo uhs_info_cons2 = { 0, 2, 2, 2, "(:)" };
static UhsInfo uhs_info_nil   = { 0, 3, 0, 0, "[]" };
static UhsInfo uhs_info_false = { 0, 4, 0, 0, "False" };
static UhsInfo uhs_info_true  = { 0, 5, 0, 0, "True" };
static UhsInfo uhs_info_unit  = { 0, 6, 0, 0, "()" };
static UhsInfo uhs_info_double = {
  0, TAG_DOUBLE, (sizeof(double) + sizeof(W) - 1) / sizeof(W), 0, "Double"
};
static UhsInfo uhs_info_float = {
  0, TAG_DOUBLE, (sizeof(double) + sizeof(W) - 1) / sizeof(W), 0, "Float"
};
#define UHS_INT_WORDS ((sizeof(int64_t) + sizeof(W) - 1) / sizeof(W))
static UhsInfo uhs_info_int = { 0, TAG_INT, UHS_INT_WORDS, 0, "Int" };

/* These immutable constructor nodes are shared with the direct-C builtins. */
static W uhs_nil_node[1]   = { (W)&uhs_info_nil };
static W uhs_false_node[1] = { (W)&uhs_info_false };
static W uhs_true_node[1]  = { (W)&uhs_info_true };
static W uhs_unit_node[1]  = { (W)&uhs_info_unit };
#define UHS_NIL   ((W)uhs_nil_node)
#define UHS_FALSE ((W)uhs_false_node)
#define UHS_TRUE  ((W)uhs_true_node)
#define UHS_UNIT  ((W)uhs_unit_node)

W uhs_builtin_unit(void) { return UHS_UNIT; }

void uhs_die(const char *msg) {
  fflush(stdout);
  fprintf(stderr, "uhs: runtime error: %s\n", msg);
  exit(1);
}

/* Every copied node occupies at least two words so the forwarding pointer
   can be stored in old[1], including zero-payload constructors.  The scan
   loop must advance by the same padded size. */
static size_t uhs_node_words(UhsInfo *info) {
  size_t total = 1 + info->size;
  return total < 2 ? 2 : total;
}

/* copy one node into to-space (fields left stale; fixed by scan loop) */
static W *uhs_copy(W **pp) {
  W *old = *pp;
  if (!uhs_in_heap(old)) return old;
  UhsInfo *info = uhs_info_at(old);
  if (info == &uhs_info_fwd) return (W *)old[1];
  size_t payload = 1 + info->size;
  size_t total = uhs_node_words(info);
  W *nw = uhs_to + uhs_scan_hp;
  uhs_scan_hp += total;
  memcpy(nw, old, payload * sizeof(W));
  if (total > payload) nw[payload] = 0;
  old[0] = (W)&uhs_info_fwd;
  old[1] = (W)nw;
  return nw;
}

static void uhs_visit(W *slot) {
  W v = *slot;
  if (v == 0 || UHS_ISIMM(v)) return;
  W *p = (W *)v;
  if (!uhs_in_heap(p)) return;      /* static node / info pointer */
  *slot = (W)uhs_copy(&p);
}

/* Follow completed updates in heap fields instead of copying a two-word
   indirection for every evaluated list tail. Never rewrite a C root here:
   an evaluator may still require the address of its original update cell.
   A small bound also makes cyclic indirections safe for the collector. */
static void uhs_visit_field(W *slot) {
  W v = *slot;
  for (unsigned hops = 0; hops < 8; ++hops) {
    if (!v || UHS_ISIMM(v) || !uhs_in_heap((W *)v)) break;
    W *p = (W *)v;
    if (uhs_info_at(p) != &uhs_info_ind) {
      *slot = (W)uhs_copy(&p);
      return;
    }
    v = p[1];
  }
  *slot = v;
  uhs_visit(slot);
}

void uhs_scan_frames(UhsRT *rt, void (*visit)(W *));

static void uhs_gc_(UhsRT *rt, size_t target_words) {
  if (target_words > (SIZE_MAX / sizeof(W)) - 16)
    uhs_die("out of memory (heap limit)");
  W *to = rt->to;
  if (target_words != uhs_heapW) {
    free(to);
    to = NULL;
  }
  if (!to) to = (W *)malloc((target_words + 16) * sizeof(W));
  if (!to) uhs_die("out of memory (GC)");
  uhs_to = to;
  uhs_scan_hp = 0;

  /* statics: mutable CAF cells (always roots) */
  for (struct UhsStatics *s = uhs_statics_list; s; s = s->next) {
    W *cell = s->cell;
    UhsInfo *info = uhs_info_at(cell);
    if (info->tag == TAG_IND) {
      uhs_visit(&cell[1]);
    } else if (info->tag == TAG_THUNK && info->size != 0) {
      uhs_die("static thunk with free vars");
    }
  }

  /* registers */
  if (rt->node && uhs_in_heap(rt->node)) {
    W *np = rt->node;
    rt->node = uhs_copy(&np);
  }
  if (rt->val && UHS_ISPTR(rt->val)) {
    W *p = (W *)rt->val;
    if (uhs_in_heap(p)) rt->val = (W)uhs_copy(&p);
  }

  /* argument registers and direct-C scoped roots */
  for (size_t i = 0; i < UHS_MAX_AR; i++) {
    uhs_visit(&rt->ar[i]);
    uhs_visit(&rt->ar2[i]);
  }
  for (UhsRoot *r = rt->roots; r; r = r->next) uhs_visit(r->slot);
  for (UhsFrame *f = rt->frames; f; f = f->next)
    for (size_t i = 0; i < f->count; i++) uhs_visit(f->slots + i);
  uhs_visit(&rt->tail_fn);
  uhs_visit(&rt->tail_arg);
  for (UhsCallback *c = uhs_callbacks; c; c = c->next)
    if (c->rt == rt) uhs_visit(&c->fn);

  /* stack */
  uhs_scan_frames(rt, uhs_visit);

  /* scan to-space until fixpoint (Cheney) */
  size_t scanned = 0;
  while (scanned < uhs_scan_hp) {
    W *node = uhs_to + scanned;
    UhsInfo *info = uhs_info_at(node);
    size_t size = info->size;
    if (info->tag == TAG_IND) {
      uhs_visit_field(&node[1]);
    } else if (info->tag == TAG_BUFFER) {
      ((UhsBlock *)node[1])->live = 1;
    } else if (info == &uhs_info_handle) {
      ((UhsStream *)node[1])->live = 1;
#ifdef UHS_WITH_PLATFORM
    } else if (info == &uhs_info_child) {
      ((UhsChild *)node[1])->live = 1;
#endif
    } else if (info->tag != TAG_DOUBLE && info->tag != TAG_INT && info != &uhs_info_bh) {
      for (size_t i = 1; i <= size; i++) uhs_visit_field(&node[i]);
    }
    scanned += uhs_node_words(info);
  }
  for (UhsBlock **p = &uhs_blocks; *p; ) {
    UhsBlock *block = *p;
    if (block->live) { block->live = 0; p = &block->next; }
    else { *p = block->next; free(block); }
  }
  for (UhsStream **p = &uhs_streams; *p; ) {
    UhsStream *stream = *p;
    if (stream->live) { stream->live = 0; p = &stream->next; }
    else {
      *p = stream->next;
      if (stream->file) fclose(stream->file);
      free(stream);
    }
  }

#ifdef UHS_WITH_PLATFORM
  for (UhsChild **p = &uhs_children; *p; ) {
    UhsChild *child = *p;
    if (child->live || !uhs_release_child(child)) { child->live = 0; p = &child->next; }
    else { *p = child->next; free(child); }
  }
#endif
#ifdef UHS_DEBUG_GC
  for (UhsRoot *r = rt->roots; r; r = r->next) {
    W v = *r->slot;
    if (v && UHS_ISPTR(v) && uhs_in_heap((W *)v)) {
      fprintf(stderr, "uhs: stale scoped root %p at %p\n", (void *)v, (void *)r->slot);
      abort();
    }
  }
#endif
  rt->to = uhs_from;
  /* An inactive large semispace has no remaining roots. Release it so
     only the live prefix of the next copy needs physical pages. Keep the
     usual ping-pong buffers for small, frequently collected heaps. */
  if (target_words != uhs_heapW || target_words >= UHS_LARGE_SPACE) {
    free(rt->to);
    rt->to = NULL;
  }
  rt->from = uhs_from = uhs_to;
  /* Keep the old limit during copying, even when growing the heap. */
  rt->heapW = uhs_heapW = target_words;
  rt->hp = uhs_from + uhs_scan_hp;
  rt->hpLim = uhs_from + uhs_heapW;
  uhs_gc_count++;
#ifdef UHS_STATS
  if (uhs_scan_hp > uhs_max_live) uhs_max_live = uhs_scan_hp;
  uhs_copied += uhs_scan_hp;
#endif
}

void uhs_gc(UhsRT *rt) {
  uhs_gc_(rt, uhs_heapW);
}

W uhs_alloc(UhsRT *rt, size_t n) {
  /* The GC forwarding pointer needs a second word even for a node whose
     payload is empty.  Reserve that padding in the from-space as well. */
  if (n < 2) n = 2;
  if (n > (size_t)(rt->hpLim - rt->hp)) {
    uhs_gc(rt);
    /* Live data may leave too little room even after collection.  Collecting
       again into a larger semispace is safe and keeps the moving-GC invariant. */
    if (n > (size_t)(rt->hpLim - rt->hp) || uhs_scan_hp > uhs_heapW - uhs_heapW / 4) {
      size_t target = uhs_heapW;
      do {
        /* Small heaps double. For large heaps leave at least a third
           free without reserving two more full semispaces. */
        size_t extra = target >= UHS_LARGE_SPACE ? target / 2 + target % 2 : target;
        if (extra > SIZE_MAX / sizeof(W) - 16 - target) uhs_die("out of memory (heap limit)");
        target += extra;
      } while (n > target - uhs_scan_hp);
      uhs_gc_(rt, target);
    }
  }
  W *p = rt->hp;
  /* A thunk with no captures still exposes word 1 as a blackhole during
     evaluation. The collector may visit that word before the IND update. */
  p[1] = 0;
  rt->hp += n;
  rt->alloced += n;
#ifdef UHS_STATS
  ++uhs_reservations;
  ++uhs_cells;
  uhs_words += n;
#endif
  return (W)p;
}

/* ---------------- stack ---------------- */

void uhs_stack_check(UhsRT *rt, size_t need) {
  if (need > SIZE_MAX - 64) uhs_die("out of memory (stack request)");
  if ((size_t)(rt->sp - rt->spLim) < need + 64) {
    size_t used = (size_t)(rt->spBase - rt->sp);
    size_t nw = uhs_stackW;
    if (nw > SIZE_MAX / 2) uhs_die("out of memory (stack limit)");
    nw *= 2;
    while (nw < used + need + 64) {
      if (nw > SIZE_MAX / 2) uhs_die("out of memory (stack limit)");
      nw *= 2;
    }
    if (nw > SIZE_MAX / sizeof(W)) uhs_die("out of memory (stack limit)");
    W *ns = (W *)malloc(nw * sizeof(W));
    if (!ns) uhs_die("out of memory (stack)");
    W *hi = ns + nw;
    memcpy(hi - used, rt->sp, used * sizeof(W));
    if (rt->spLim) free(rt->spLim);
    rt->sp = hi - used;
    rt->spBase = hi;
    rt->spLim = ns;
    uhs_stackW = nw;
  }
}

/* ---------------- value helpers (for runtime C) ---------------- */

static int uhs_imm_fits(int64_t i) {
  if (sizeof(W) >= sizeof(int64_t))
    return i >= -(INT64_C(1) << 61) && i < (INT64_C(1) << 61);
  return i >= -(INT64_C(1) << 29) && i < (INT64_C(1) << 29);
}

W uhs_mk_int(UhsRT *rt, int64_t i) {
  W p;
  W *node;
  if (uhs_imm_fits(i)) return UHS_MKINT(i);
  p = uhs_alloc(rt, 1 + UHS_INT_WORDS);
  node = (W *)p;
  node[0] = (W)&uhs_info_int;
  memset(node + 1, 0, UHS_INT_WORDS * sizeof(W));
  memcpy(node + 1, &i, sizeof i);
  return p;
}

W uhs_mk_char(UhsRT *rt, uint32_t c) { (void)rt; return UHS_MKCHAR(c); }

static int64_t uhs_boxed_int(W v) {
  int64_t i;
  memcpy(&i, (W *)v + 1, sizeof i);
  return i;
}

int uhs_is_int_value(W v) {
  if (UHS_ISIMM(v)) return (v & 3) == 1;
  return v != 0 && uhs_info_at((W *)v)->tag == TAG_INT;
}

int64_t uhs_int_value(W v) {
  if (UHS_ISIMM(v)) return UHS_INTVAL(v);
  return uhs_boxed_int(v);
}

W uhs_mk_double(UhsRT *rt, double d) {
  W p = uhs_alloc(rt, 1 + (sizeof(double) + sizeof(W) - 1) / sizeof(W));
  W *node = (W *)p;
  size_t n = (sizeof(double) + sizeof(W) - 1) / sizeof(W);
  node[0] = (W)&uhs_info_double;
  memset(node + 1, 0, n * sizeof(W));
  memcpy(node + 1, &d, sizeof d);
  return p;
}

W uhs_mk_float(UhsRT *rt, float f) {
  W v = uhs_mk_double(rt,(double)f);
  ((W *)v)[0] = (W)&uhs_info_float;
  return v;
}

static int uhs_single(W v) {
  return v && UHS_ISPTR(v) && uhs_info_at((W *)v) == &uhs_info_float;
}

double uhs_double_val(W v) {
  double d;
  memcpy(&d, (W *)v + 1, sizeof d);
  return d;
}

static void uhs_push_root(UhsRT *rt, UhsRoot *root, W *slot) {
  root->slot = slot;
  root->next = rt->roots;
  rt->roots = root;
}

static void uhs_pop_root(UhsRT *rt, UhsRoot *root) {
  rt->roots = root->next;
}

W uhs_mk_cons(UhsRT *rt, W h, W t) {
  UhsRoot rh, rtail;
  W p;
  W *n;
  uhs_push_root(rt, &rh, &h);
  uhs_push_root(rt, &rtail, &t);
  p = uhs_alloc(rt, 3);
  n = (W *)p;
  n[0] = (W)&uhs_info_cons2;
  n[1] = h;
  n[2] = t;
  uhs_pop_root(rt, &rtail);
  uhs_pop_root(rt, &rh);
  return p;
}

W uhs_mk_nil(UhsRT *rt) {
  (void)rt;
  return UHS_NIL;
}

/* Each cell in a reservation has its own header. The collector can move
   or discard them independently. Initialize without further allocation. */
static W *uhs_list_space(UhsRT *rt, size_t extra_words, size_t extra_cells) {
  W *p = (W *)uhs_alloc(rt,3 + extra_words);
#ifdef UHS_STATS
  uhs_cells += extra_cells;
#else
  (void)extra_cells;
#endif
  p[0] = (W)&uhs_info_cons2;
  return p;
}

/* Nonempty runs of cons cells and two-field list thunks have a uniform
   three-word layout. Only enumeration tails can have a different size. */
static W *uhs_list_cells(UhsRT *rt, size_t count) {
  return uhs_list_space(rt,3*(count-1),count-1);
}

/* The input is stable native storage, or a view whose owner the caller
   roots. Only the suffix is a managed pointer across reservations. Do not
   inspect it: it may be the next lazy read on an open handle. */
enum UhsUnits { UHS_SCALARS, UHS_OCTETS, UHS_BYTES };
static W uhs_prepend_units(UhsRT *rt, const void *src, size_t count, enum UhsUnits kind, W tail) {
  UhsRoot root;
  uhs_push_root(rt,&root,&tail);
  while (count) {
    size_t n = count > 256 ? 256 : count;
    W *base = uhs_list_cells(rt,n);
    while (n) {
      --count;
      uint32_t c = kind == UHS_SCALARS ? ((const uint32_t *)src)[count]
                                       : ((const unsigned char *)src)[count];
      W *p = base + 3*(--n);
      p[0] = (W)&uhs_info_cons2;
      p[1] = kind == UHS_BYTES ? UHS_MKINT(c) : UHS_MKCHAR(c);
      p[2] = tail;
      tail = (W)p;
    }
  }
  uhs_pop_root(rt,&root);
  return tail;
}

W uhs_prepend_chars(UhsRT *rt, const uint32_t *s, size_t count, W tail) {
  return uhs_prepend_units(rt,s,count,UHS_SCALARS,tail);
}

W uhs_prepend_string(UhsRT *rt, const char *s, W tail) {
  return uhs_prepend_units(rt,s,strlen(s),UHS_OCTETS,tail);
}

W uhs_mk_chars(UhsRT *rt, const uint32_t *s, size_t count) {
  return uhs_prepend_chars(rt,s,count,UHS_NIL);
}

W uhs_mk_string(UhsRT *rt, const char *s) {
  return uhs_prepend_string(rt,s,UHS_NIL);
}

/* ---------------- direct-C eval/apply and builtins ----------------

   Runtime entry labels occupy 1..999.  Generated programs use 1000 and up.
   Builtin closures are immutable static FUN nodes; lazy computations and IO
   actions with captured values use heap nodes with the static info tables
   below. */

enum {
  L_ADD = 1, L_SUB, L_MUL, L_DIV, L_MOD, L_QUOT, L_REM,
  L_DDIV, L_DPOW, L_IPOW, L_EQ, L_NE, L_LT, L_LE, L_GT, L_GE,
  L_MIN, L_MAX, L_AND, L_OR, L_NOT, L_NEGATE, L_ID, L_CONST,
  L_FLIP, L_COMPOSE, L_APPLY, L_SEQ, L_APPEND, L_INDEX, L_HEAD,
  L_TAIL, L_NULL, L_LENGTH, L_REVERSE, L_CONCAT, L_MAP, L_FILTER,
  L_CONCATMAP, L_FOLDR, L_ANDLIST, L_ORLIST, L_FST, L_SND, L_SHOW,
  L_ERROR, L_UNDEFINED, L_ORD, L_CHR, L_FROMENUM, L_TOENUM, L_PRINT, L_PUTSTR, L_PUTSTRLN,
  L_PUTCHAR, L_GETLINE, L_GETCHAR, L_RETURN, L_BIND, L_THEN, L_FMAP,
  L_ENUMFROM, L_ENUMFROMTO, L_ENUMFROMTHEN, L_ENUMFROMTHENTO,
  L_RANGE_LENGTH, L_SUM_RANGE, L_SUM_MAP_RANGE,
  L_COUNT_IF, L_FLAT_COUNT, L_FLAT_LENGTH, L_LAST_TAKE,
  L_FOLD_FILTER, L_FOLD_MAP, L_SHOWN_LENGTH,
  L_FOLD_PACKED, L_FILTER_PACKED, L_SUM_PACKED, L_PRODUCT_PACKED, L_COUNT_PACKED,

  L_H_APPEND = 200, L_H_APPLY, L_H_MAP, L_H_FILTER, L_H_CONCAT,
  L_H_CONCATMAP, L_H_FOLDR, L_H_ENUMFROM, L_H_ENUMFROMTO,
  L_H_ENUMFROMTHEN, L_H_ENUMFROMTHENTO,
  L_H_APPLY2,

  L_H_IO_PRINT = 300, L_H_IO_PUTSTR, L_H_IO_PUTSTRLN, L_H_IO_PUTCHAR,
  L_H_IO_RETURN, L_H_IO_BIND, L_H_IO_THEN, L_H_IO_FMAP,
  L_HOST_ARGS, L_HOST_EXIT, L_HOST_ENV, L_HOST_READ, L_HOST_WRITE,
  L_HOST_ERROR, L_HOST_COMMAND, L_IO_ENV, L_IO_READ, L_IO_WRITE,
  L_IO_ERROR, L_IO_COMMAND, L_HOST_EXISTS, L_IO_EXISTS,
  L_NADD, L_NSUB, L_NMUL, L_NPOW, L_SQRT, L_PI, L_FROM_INT, L_SHIFTL, L_ROUND, L_TO_FLOAT,
  L_PTR_ADD, L_PTR_CAST, L_SZDOUBLE, L_SZBYTE, L_STDOUT,
  L_NEW_CHAN, L_NEW_CELL, L_TRACE, L_MY_THREAD, L_SYSTEM_INFO, L_XOR,
  L_UNSAFE_IO, L_USER_ERROR, L_IO_MESSAGE, L_IS_USER, L_IS_MISSING,
  L_IS_PERMISSION, L_IS_EOF, L_SHOWS, L_H_READ_CHUNK, L_SHOW_AS,
  L_TO_LOWER, L_TO_UPPER, L_IS_SPACE, L_IS_DIGIT,
  L_IS_ALPHA, L_IS_ALPHA_NUM, L_IS_UPPER, L_IS_LOWER, L_IS_HEX, L_DIGIT_INT, L_INT_DIGIT, L_DOUBLE_FLOAT, L_FLOAT_DOUBLE,
  L_IS_NAN, L_IS_INFINITE, L_IS_NEG_ZERO,
  L_ZADD, L_ZSUB, L_ZMUL, L_ZPOW, L_ZQUOT, L_ZREM, L_ZDIV, L_ZMOD,
  L_ZNEG, L_ZABS, L_ZNARROW, L_RATIO_D, L_RATIO_F, L_SIGNIFICAND, L_EXPONENT, L_SCALAR_ABS,
  L_ENCODE_D, L_ENCODE_F, L_READ_D, L_READ_F,
  L_TPACK, L_TUNPACK, L_TLEN, L_TAPPEND, L_TCONCAT, L_TEMPTY,
  L_ENCODE_UTF8, L_BPACK, L_BUNPACK, L_BLEN, L_BAPPEND, L_BCONCAT, L_BEMPTY,
  L_PACK_EXCEPTION, L_CASE_EXCEPTION, L_DISPLAY_EXCEPTION,
  L_DECODE_UTF8, L_BTAKE, L_BDROP, L_BINDEX, L_THROW_PURE,
  L_READ_INT = 500, L_PRINTF, L_MALLOC, L_MALLOC0, L_PEEK_D, L_POKE_D,
  L_PEEK_B, L_POKE_B, L_GET_D, L_SET_D, L_GET_B, L_SET_B,
  L_NEW_REF, L_READ_REF, L_WRITE_REF, L_MOD_REF, L_STRICT_REF, L_SWAP_REF, L_ATOMIC_REF,
  L_BREAD, L_FULL_CELL, L_EXIT_CODE, L_SYSTEM, L_SPAWN, L_CHILD_PIPE, L_WAIT_CHILD, L_ENVIRONMENT, L_EXEC_PATH,
  L_NOW_NS, L_EXISTS_FILE, L_EXISTS_DIR, L_FILE_SIZE, L_MTIME_NS, L_SET_MTIME_NS,
  L_MAKE_DIR, L_REMOVE_FILE, L_REMOVE_DIR, L_CHANGE_DIR, L_CANONICAL, L_COPY_FILE, L_LIST_DIR,
  L_THROW_IO, L_THROW_ANY, L_EVALUATE, L_NEW_CALLBACK, L_FREE_CALLBACK, L_NEW_CSTRING, L_PEEK_CSTRING, L_OPEN, L_OPEN_BINARY,
  L_CLOSE, L_FLUSH, L_CLOSED, L_IS_OPEN, L_EOF,
  L_HGET, L_HGETLINE, L_HGETCONTENTS, L_STRICT_CONTENTS, L_HPUT, L_HPUTLN, L_GET_BUF, L_PUT_BYTES, L_PUT_BUF,
  L_CATCH_IO, L_CATCH_ANY,
  L_FORK, L_SEND, L_RECEIVE, L_PUT_CELL, L_TAKE_CELL, L_READ_CELL, L_TRY_PUT, L_ACTION_END,
  L_DELAY = 100
};

#define UHS_STATIC_FUN(cname, label_id, arity_, public_name)             \
  static UhsInfo uhs_info_##cname = {                                    \
    label_id, TAG_FUN, 0, arity_, public_name                            \
  };                                                                     \
  W uhs_fun_##cname[1] = { (W)&uhs_info_##cname }

UHS_STATIC_FUN(add, L_ADD, 2, "+");
UHS_STATIC_FUN(sub, L_SUB, 2, "-");
UHS_STATIC_FUN(mul, L_MUL, 2, "*");
UHS_STATIC_FUN(div, L_DIV, 2, "div");
UHS_STATIC_FUN(mod, L_MOD, 2, "mod");
UHS_STATIC_FUN(quot, L_QUOT, 2, "quot");
UHS_STATIC_FUN(rem, L_REM, 2, "rem");
UHS_STATIC_FUN(ddiv, L_DDIV, 2, "/");
UHS_STATIC_FUN(dpow, L_DPOW, 2, "**");
UHS_STATIC_FUN(ipow, L_IPOW, 2, "^");
UHS_STATIC_FUN(eq, L_EQ, 2, "==");
UHS_STATIC_FUN(ne, L_NE, 2, "/=");
UHS_STATIC_FUN(lt, L_LT, 2, "<");
UHS_STATIC_FUN(le, L_LE, 2, "<=");
UHS_STATIC_FUN(gt, L_GT, 2, ">");
UHS_STATIC_FUN(ge, L_GE, 2, ">=");
UHS_STATIC_FUN(min, L_MIN, 2, "min");
UHS_STATIC_FUN(max, L_MAX, 2, "max");
UHS_STATIC_FUN(and, L_AND, 2, "&&");
UHS_STATIC_FUN(or, L_OR, 2, "||");
UHS_STATIC_FUN(not, L_NOT, 1, "not");
UHS_STATIC_FUN(negate, L_NEGATE, 1, "negate");
UHS_STATIC_FUN(id, L_ID, 1, "id");
UHS_STATIC_FUN(const, L_CONST, 2, "const");
UHS_STATIC_FUN(flip, L_FLIP, 3, "flip");
UHS_STATIC_FUN(compose, L_COMPOSE, 3, ".");
UHS_STATIC_FUN(apply, L_APPLY, 2, "$");
UHS_STATIC_FUN(seq, L_SEQ, 2, "seq");
UHS_STATIC_FUN(append, L_APPEND, 2, "++");
UHS_STATIC_FUN(index, L_INDEX, 2, "!!");
UHS_STATIC_FUN(head, L_HEAD, 1, "head");
UHS_STATIC_FUN(tail, L_TAIL, 1, "tail");
UHS_STATIC_FUN(null, L_NULL, 1, "null");
UHS_STATIC_FUN(length, L_LENGTH, 1, "length");
UHS_STATIC_FUN(reverse, L_REVERSE, 1, "reverse");
UHS_STATIC_FUN(concat, L_CONCAT, 1, "concat");
UHS_STATIC_FUN(map, L_MAP, 2, "map");
UHS_STATIC_FUN(filter, L_FILTER, 2, "filter");
UHS_STATIC_FUN(concatmap, L_CONCATMAP, 2, "concatMap");
UHS_STATIC_FUN(foldr, L_FOLDR, 3, "foldr");
UHS_STATIC_FUN(andlist, L_ANDLIST, 1, "and");
UHS_STATIC_FUN(orlist, L_ORLIST, 1, "or");
UHS_STATIC_FUN(fst, L_FST, 1, "fst");
UHS_STATIC_FUN(snd, L_SND, 1, "snd");
UHS_STATIC_FUN(show, L_SHOW, 1, "show");
UHS_STATIC_FUN(shownLength, L_SHOWN_LENGTH, 1, "shownLength");
UHS_STATIC_FUN(error, L_ERROR, 1, "error");
UHS_STATIC_FUN(ord, L_ORD, 1, "ord");
UHS_STATIC_FUN(chr, L_CHR, 1, "chr");
UHS_STATIC_FUN(fromEnum, L_FROMENUM, 1, "fromEnum");
UHS_STATIC_FUN(toEnum, L_TOENUM, 1, "toEnum");
UHS_STATIC_FUN(print, L_PRINT, 1, "print");
UHS_STATIC_FUN(putstr, L_PUTSTR, 1, "putStr");
UHS_STATIC_FUN(putstrln, L_PUTSTRLN, 1, "putStrLn");
UHS_STATIC_FUN(putchar, L_PUTCHAR, 1, "putChar");
UHS_STATIC_FUN(getline, L_GETLINE, 1, "getLine");
UHS_STATIC_FUN(getchar, L_GETCHAR, 1, "getChar");
UHS_STATIC_FUN(return, L_RETURN, 1, "return");
UHS_STATIC_FUN(bind, L_BIND, 2, ">>=");
UHS_STATIC_FUN(then, L_THEN, 2, ">>");
UHS_STATIC_FUN(fmap, L_FMAP, 2, "fmap");
UHS_STATIC_FUN(enumfrom, L_ENUMFROM, 1, "enumFrom");
UHS_STATIC_FUN(enumfromto, L_ENUMFROMTO, 2, "enumFromTo");
UHS_STATIC_FUN(enumfromthen, L_ENUMFROMTHEN, 2, "enumFromThen");
UHS_STATIC_FUN(enumfromthento, L_ENUMFROMTHENTO, 3, "enumFromThenTo");
UHS_STATIC_FUN(rangeLength, L_RANGE_LENGTH, 2, "rangeLength");
UHS_STATIC_FUN(sumRange, L_SUM_RANGE, 2, "sumRange");
UHS_STATIC_FUN(sumMapRange, L_SUM_MAP_RANGE, 3, "sumMapRange");
UHS_STATIC_FUN(countIf, L_COUNT_IF, 2, "countIf");
UHS_STATIC_FUN(flatCount, L_FLAT_COUNT, 3, "flatCount");
UHS_STATIC_FUN(flatLength, L_FLAT_LENGTH, 2, "flatLength");
UHS_STATIC_FUN(lastTake, L_LAST_TAKE, 2, "lastTake");
UHS_STATIC_FUN(foldFilter, L_FOLD_FILTER, 4, "foldFilter");
UHS_STATIC_FUN(foldMap, L_FOLD_MAP, 4, "foldMap");
UHS_STATIC_FUN(foldPacked, L_FOLD_PACKED, 4, "foldPacked");
UHS_STATIC_FUN(filterPacked, L_FILTER_PACKED, 4, "filterPacked");
UHS_STATIC_FUN(sumPacked, L_SUM_PACKED, 2, "sumPacked");
UHS_STATIC_FUN(productPacked, L_PRODUCT_PACKED, 2, "productPacked");
UHS_STATIC_FUN(countPacked, L_COUNT_PACKED, 2, "countPacked");
UHS_STATIC_FUN(numAdd,L_NADD,2,"num+");
UHS_STATIC_FUN(numSub,L_NSUB,2,"num-");
UHS_STATIC_FUN(numMul,L_NMUL,2,"num*");
UHS_STATIC_FUN(numPow,L_NPOW,2,"num^");
UHS_STATIC_FUN(sqrt,L_SQRT,1,"sqrt");
UHS_STATIC_FUN(fromIntegral,L_FROM_INT,1,"fromIntegral");
UHS_STATIC_FUN(intToFloat,L_TO_FLOAT,1,"intToFloat");
UHS_STATIC_FUN(round,L_ROUND,1,"round");
UHS_STATIC_FUN(shiftL,L_SHIFTL,2,"shiftL");
UHS_STATIC_FUN(plusPtr,L_PTR_ADD,2,"plusPtr");
UHS_STATIC_FUN(castPtr,L_PTR_CAST,1,"castPtr");
UHS_STATIC_FUN(sizeDouble,L_SZDOUBLE,1,"sizeOfDouble");
UHS_STATIC_FUN(sizeByte,L_SZBYTE,1,"sizeOfByte");
UHS_STATIC_FUN(newChan,L_NEW_CHAN,1,"newChan");
UHS_STATIC_FUN(newEmptyMVar,L_NEW_CELL,1,"newEmptyMVar");
UHS_STATIC_FUN(myThreadId,L_MY_THREAD,1,"myThreadId");
UHS_STATIC_FUN(hostSystem,L_SYSTEM_INFO,1,"hostSystem");
UHS_STATIC_FUN(xorInt,L_XOR,2,"xor");
UHS_STATIC_FUN(trace,L_TRACE,2,"trace");
UHS_STATIC_FUN(unsafePerformIO,L_UNSAFE_IO,1,"unsafePerformIO");
UHS_STATIC_FUN(userError,L_USER_ERROR,1,"userError");
UHS_STATIC_FUN(packException,L_PACK_EXCEPTION,3,"packException");
UHS_STATIC_FUN(throwPure,L_THROW_PURE,1,"throw");
UHS_STATIC_FUN(caseException,L_CASE_EXCEPTION,3,"caseException");
UHS_STATIC_FUN(displayException,L_DISPLAY_EXCEPTION,1,"displayException");
UHS_STATIC_FUN(ioeGetErrorString,L_IO_MESSAGE,1,"ioeGetErrorString");
UHS_STATIC_FUN(isUserError,L_IS_USER,1,"isUserError");
UHS_STATIC_FUN(isDoesNotExistError,L_IS_MISSING,1,"isDoesNotExistError");
UHS_STATIC_FUN(isPermissionError,L_IS_PERMISSION,1,"isPermissionError");
UHS_STATIC_FUN(isEOFError,L_IS_EOF,1,"isEOFError");
UHS_STATIC_FUN(shows,L_SHOWS,2,"shows");
UHS_STATIC_FUN(showAs,L_SHOW_AS,2,"showAs");
UHS_STATIC_FUN(toLower,L_TO_LOWER,1,"toLower");
UHS_STATIC_FUN(toUpper,L_TO_UPPER,1,"toUpper");
UHS_STATIC_FUN(isSpace,L_IS_SPACE,1,"isSpace");
UHS_STATIC_FUN(isDigit,L_IS_DIGIT,1,"isDigit");
UHS_STATIC_FUN(isAlpha,L_IS_ALPHA,1,"isAlpha");
UHS_STATIC_FUN(isAlphaNum,L_IS_ALPHA_NUM,1,"isAlphaNum");
UHS_STATIC_FUN(isUpper,L_IS_UPPER,1,"isUpper");
UHS_STATIC_FUN(isLower,L_IS_LOWER,1,"isLower");
UHS_STATIC_FUN(isHexDigit,L_IS_HEX,1,"isHexDigit");
UHS_STATIC_FUN(digitToInt,L_DIGIT_INT,1,"digitToInt");
UHS_STATIC_FUN(intToDigit,L_INT_DIGIT,1,"intToDigit");
UHS_STATIC_FUN(double2Float,L_DOUBLE_FLOAT,1,"double2Float");
UHS_STATIC_FUN(float2Double,L_FLOAT_DOUBLE,1,"float2Double");
UHS_STATIC_FUN(isNaN,L_IS_NAN,1,"isNaN");
UHS_STATIC_FUN(isInfinite,L_IS_INFINITE,1,"isInfinite");
UHS_STATIC_FUN(isNegativeZero,L_IS_NEG_ZERO,1,"isNegativeZero");
#define UHS_INTEGER_OPS(X) \
  X(integerAdd,L_ZADD,2) X(integerSub,L_ZSUB,2) X(integerMul,L_ZMUL,2) X(integerPow,L_ZPOW,2) \
  X(integerQuot,L_ZQUOT,2) X(integerRem,L_ZREM,2) X(integerDiv,L_ZDIV,2) X(integerMod,L_ZMOD,2) \
  X(integerNegate,L_ZNEG,1) X(integerAbs,L_ZABS,1) X(integerToInt,L_ZNARROW,1) \
  X(ratioToDouble,L_RATIO_D,2) X(ratioToFloat,L_RATIO_F,2) \
  X(binaryMantissa,L_SIGNIFICAND,1) X(binaryExponent,L_EXPONENT,1) X(scalarAbs,L_SCALAR_ABS,1) \
  X(encodeDouble,L_ENCODE_D,2) X(encodeSingle,L_ENCODE_F,2) X(readDoublePrim,L_READ_D,1) X(readFloatPrim,L_READ_F,1)
#define UHS_INTEGER_FUN(n,l,a) UHS_STATIC_FUN(n,l,a,#n);
UHS_INTEGER_OPS(UHS_INTEGER_FUN)
UHS_STATIC_FUN(textPack,L_TPACK,1,"textPack");
UHS_STATIC_FUN(textUnpack,L_TUNPACK,1,"textUnpack");
UHS_STATIC_FUN(textLength,L_TLEN,1,"textLength");
UHS_STATIC_FUN(textAppend,L_TAPPEND,2,"textAppend");
UHS_STATIC_FUN(textConcat,L_TCONCAT,1,"textConcat");
static UhsInfo uhs_info_empty_text = {L_TEMPTY,TAG_THUNK,0,0,"empty Text"};
static W uhs_empty_text[2] = {(W)&uhs_info_empty_text,0};
UHS_STATIC_FUN(encodeUtf8,L_ENCODE_UTF8,1,"encodeUtf8");
UHS_STATIC_FUN(decodeUtf8,L_DECODE_UTF8,1,"decodeUtf8");
UHS_STATIC_FUN(bytesTake,L_BTAKE,2,"bytesTake");
UHS_STATIC_FUN(bytesDrop,L_BDROP,2,"bytesDrop");
UHS_STATIC_FUN(bytesIndex,L_BINDEX,2,"bytesIndex");
UHS_STATIC_FUN(bytesPack,L_BPACK,1,"bytesPack");
UHS_STATIC_FUN(bytesUnpack,L_BUNPACK,1,"bytesUnpack");
UHS_STATIC_FUN(bytesLength,L_BLEN,1,"bytesLength");
UHS_STATIC_FUN(bytesAppend,L_BAPPEND,2,"bytesAppend");
UHS_STATIC_FUN(bytesConcat,L_BCONCAT,1,"bytesConcat");
static UhsInfo uhs_info_empty_bytes = {L_BEMPTY,TAG_THUNK,0,0,"empty ByteString"};
static W uhs_empty_bytes[2] = {(W)&uhs_info_empty_bytes,0};
static UhsInfo uhs_info_pi = {L_PI,TAG_THUNK,0,0,"pi"};
static W uhs_pi[2] = {(W)&uhs_info_pi,0};

#define UHS_ACTIONS(X) \
  X(catch,L_CATCH_IO,2) X(ioError,L_THROW_IO,1) \
  X(catchAny,L_CATCH_ANY,2) X(throwAny,L_THROW_ANY,1) \
  X(evaluate,L_EVALUATE,1) \
  X(exitCodePrim,L_EXIT_CODE,1) X(systemPrim,L_SYSTEM,1) X(spawnPrim,L_SPAWN,3) \
  X(newMVar,L_FULL_CELL,1) X(copyFileWithMetadata,L_COPY_FILE,2) \
  X(bytesReadFile,L_BREAD,1) \
  X(childPipePrim,L_CHILD_PIPE,2) X(waitChildPrim,L_WAIT_CHILD,1) \
  X(environmentPrim,L_ENVIRONMENT,1) X(executablePrim,L_EXEC_PATH,1) \
  X(nowNS,L_NOW_NS,1) X(doesFileExist,L_EXISTS_FILE,1) X(doesDirectoryExist,L_EXISTS_DIR,1) \
  X(getFileSize,L_FILE_SIZE,1) X(mtimeNS,L_MTIME_NS,1) X(setMtimeNS,L_SET_MTIME_NS,2) \
  X(makeDirPrim,L_MAKE_DIR,2) X(removeFile,L_REMOVE_FILE,1) X(removeDirectory,L_REMOVE_DIR,1) \
  X(setCurrentDirectory,L_CHANGE_DIR,1) \
  X(canonicalizePath,L_CANONICAL,1) X(getDirectoryContents,L_LIST_DIR,1) \
  X(newCString,L_NEW_CSTRING,1) X(peekCString,L_PEEK_CSTRING,1) \
  X(registerStringCallback,L_NEW_CALLBACK,1) X(releaseStringCallback,L_FREE_CALLBACK,1) \
  X(openTextPrim,L_OPEN,2) X(openBinaryPrim,L_OPEN_BINARY,2) \
  X(hClose,L_CLOSE,1) X(hFlush,L_FLUSH,1) X(hIsClosed,L_CLOSED,1) X(hIsEOF,L_EOF,1) \
  X(hGetChar,L_HGET,1) X(hGetLine,L_HGETLINE,1) X(hGetContents,L_HGETCONTENTS,1) \
  X(hGetContentsStrict,L_STRICT_CONTENTS,1) X(hIsOpen,L_IS_OPEN,1) \
  X(hGetBuf,L_GET_BUF,3) \
  X(hPutBytes,L_PUT_BYTES,2) \
  X(readIO,L_READ_INT,1) X(printf,L_PRINTF,2) X(mallocBytes,L_MALLOC,1) \
  X(mallocArray0,L_MALLOC0,1) X(peekDouble,L_PEEK_D,1) X(pokeDouble,L_POKE_D,2) \
  X(peekByte,L_PEEK_B,1) X(pokeByte,L_POKE_B,2) X(peekElemOffDouble,L_GET_D,2) \
  X(pokeElemOffDouble,L_SET_D,3) X(peekElemOffByte,L_GET_B,2) X(pokeElemOffByte,L_SET_B,3) \
  X(hPutBuf,L_PUT_BUF,3) X(forkIO,L_FORK,1) X(writeChan,L_SEND,2) X(readChan,L_RECEIVE,1) \
  X(hPutStr,L_HPUT,2) X(hPutStrLn,L_HPUTLN,2) \
  X(newIORef,L_NEW_REF,1) X(readIORef,L_READ_REF,1) X(writeIORef,L_WRITE_REF,2) \
  X(modifyIORef,L_MOD_REF,2) X(modifyIORefStrict,L_STRICT_REF,2) \
  X(atomicSwapIORef,L_SWAP_REF,2) X(atomicModifyStrict,L_ATOMIC_REF,2) \
  X(readMVar,L_READ_CELL,1) X(tryPutMVar,L_TRY_PUT,2) \
  X(putMVar,L_PUT_CELL,2) X(takeMVar,L_TAKE_CELL,1)
#define UHS_ACTION_FUN(n,l,a) UHS_STATIC_FUN(n,l,a,#n);
UHS_ACTIONS(UHS_ACTION_FUN)
#define UHS_ACTION_INFO(n,l,a) [l-L_READ_INT] = {l+L_DELAY,TAG_FUN,a,1,"IO." #n},
static UhsInfo uhs_actions[] = { UHS_ACTIONS(UHS_ACTION_INFO) };
static UhsInfo uhs_read_chunk = {L_H_READ_CHUNK,TAG_THUNK,1,0,"hGetContents"};
UHS_STATIC_FUN(hostArgs, L_HOST_ARGS, 1, "hostArgs");
UHS_STATIC_FUN(hostExit, L_HOST_EXIT, 1, "hostExit");
UHS_STATIC_FUN(hostEnv, L_HOST_ENV, 1, "hostEnv");
UHS_STATIC_FUN(hostRead, L_HOST_READ, 1, "hostRead");
UHS_STATIC_FUN(hostExists, L_HOST_EXISTS, 1, "hostExists");
UHS_STATIC_FUN(hostWrite, L_HOST_WRITE, 2, "hostWrite");
UHS_STATIC_FUN(hostError, L_HOST_ERROR, 1, "hostError");
UHS_STATIC_FUN(hostCommand, L_HOST_COMMAND, 1, "hostCommand");

#undef UHS_STATIC_FUN

static UhsInfo uhs_info_undefined = {
  L_UNDEFINED, TAG_THUNK, 0, 0, "undefined"
};
/* The unused second word becomes the IND target after evaluation. */
static W uhs_undefined_node[2] = { (W)&uhs_info_undefined, 0 };

static UhsInfo uhs_info_h_append = { L_H_APPEND, TAG_THUNK, 2, 0, "++-tail" };
static UhsInfo uhs_info_h_apply = { L_H_APPLY, TAG_THUNK, 2, 0, "apply-thunk" };
static UhsInfo uhs_info_h_apply2 = { L_H_APPLY2, TAG_THUNK, 3, 0, "apply2-thunk" };
static UhsInfo uhs_info_h_map = { L_H_MAP, TAG_THUNK, 2, 0, "map-tail" };
static UhsInfo uhs_info_h_filter = { L_H_FILTER, TAG_THUNK, 2, 0, "filter-tail" };
static UhsInfo uhs_info_h_concat = { L_H_CONCAT, TAG_THUNK, 1, 0, "concat-tail" };
static UhsInfo uhs_info_h_concatmap = { L_H_CONCATMAP, TAG_THUNK, 2, 0, "concatMap-tail" };
static UhsInfo uhs_info_h_foldr = { L_H_FOLDR, TAG_THUNK, 3, 0, "foldr-tail" };
static UhsInfo uhs_info_h_enumfrom = { L_H_ENUMFROM, TAG_THUNK, 1, 0, "enumFrom-tail" };
static UhsInfo uhs_info_h_enumfromto = { L_H_ENUMFROMTO, TAG_THUNK, 2, 0, "enumFromTo-tail" };
static UhsInfo uhs_info_h_enumfromthen = { L_H_ENUMFROMTHEN, TAG_THUNK, 2, 0, "enumFromThen-tail" };
static UhsInfo uhs_info_h_enumfromthento = { L_H_ENUMFROMTHENTO, TAG_THUNK, 3, 0, "enumFromThenTo-tail" };

static UhsInfo uhs_info_io_print = { L_H_IO_PRINT, TAG_FUN, 1, 1, "IO.print" };
static UhsInfo uhs_info_io_putstr = { L_H_IO_PUTSTR, TAG_FUN, 1, 1, "IO.putStr" };
static UhsInfo uhs_info_io_putstrln = { L_H_IO_PUTSTRLN, TAG_FUN, 1, 1, "IO.putStrLn" };
static UhsInfo uhs_info_io_putchar = { L_H_IO_PUTCHAR, TAG_FUN, 1, 1, "IO.putChar" };
static UhsInfo uhs_info_io_return = { L_H_IO_RETURN, TAG_FUN, 1, 1, "IO.return" };
static UhsInfo uhs_info_io_bind = { L_H_IO_BIND, TAG_FUN, 2, 1, "IO.>>=" };
static UhsInfo uhs_info_io_then = { L_H_IO_THEN, TAG_FUN, 2, 1, "IO.>>" };
static UhsInfo uhs_info_io_fmap = { L_H_IO_FMAP, TAG_FUN, 2, 1, "IO.fmap" };
static UhsInfo uhs_info_io_env = { L_IO_ENV, TAG_FUN, 1, 1, "IO.hostEnv" };
static UhsInfo uhs_info_io_read = { L_IO_READ, TAG_FUN, 1, 1, "IO.hostRead" };
static UhsInfo uhs_info_io_exists = { L_IO_EXISTS, TAG_FUN, 1, 1, "IO.hostExists" };
static UhsInfo uhs_info_io_write = { L_IO_WRITE, TAG_FUN, 2, 1, "IO.hostWrite" };
static UhsInfo uhs_info_io_error = { L_IO_ERROR, TAG_FUN, 1, 1, "IO.hostError" };
static UhsInfo uhs_info_io_command = { L_IO_COMMAND, TAG_FUN, 1, 1, "IO.hostCommand" };

static UhsInfo uhs_info_pap[UHS_MAX_AR];

static W uhs_make_node(UhsRT *rt, UhsInfo *info, int nfields,
                       W a, W b, W c) {
  UhsRoot ra, rb, rc;
  W value;
  W *node;
  uhs_push_root(rt, &ra, &a);
  uhs_push_root(rt, &rb, &b);
  uhs_push_root(rt, &rc, &c);
  value = uhs_alloc(rt, (size_t)nfields + 1);
  node = (W *)value;
  node[0] = (W)info;
  if (nfields > 0) node[1] = a;
  if (nfields > 1) node[2] = b;
  if (nfields > 2) node[3] = c;
  uhs_pop_root(rt, &rc);
  uhs_pop_root(rt, &rb);
  uhs_pop_root(rt, &ra);
  return value;
}

static W uhs_int_binary(UhsRT *rt, int op, W a, W b);

/* The contiguous binary Int entries share operand order and the pending
   update stack. Keep partial operations lazy until the divisor is known. */
static int uhs_int_op(int label) { return label >= L_ADD && label <= L_REM; }

/* Small lazy applications share two entries instead of generating a C
   function per site. As with a normal thunk, evaluation updates the node. */
W uhs_defer(UhsRT *rt, W fn, W x, W y) {
  /* Total primitives on values already in WHNF need no heap thunk. This
     must not enter either operand: even an unused argument can diverge. */
  if (fn == (W)uhs_fun_id && !y) return x;
  if (fn == (W)uhs_fun_const && y) return x;
  if (y && fn && UHS_ISPTR(fn)) {
    UhsInfo *info = uhs_info_at((W *)fn);
    if (info->tag == TAG_FUN && uhs_int_op((int)info->entry) &&
        uhs_is_int_value(x) && uhs_is_int_value(y) &&
        (info->entry <= L_MUL || uhs_int_value(y) != 0))
      return uhs_int_binary(rt,(int)info->entry,x,y);
  }
  return uhs_make_node(rt,y ? &uhs_info_h_apply2 : &uhs_info_h_apply,y ? 3 : 2,fn,x,y);
}

/* A raised exception and a successful action returning an IOError are
   different values. The scheduler consumes the former without forcing the
   latter. Both travel through the normal GC roots. */
static W uhs_raise(UhsRT *rt, W ex) {
  return uhs_make_node(rt,&uhs_info_failure,1,ex,0,0);
}

static W uhs_io_failure(UhsRT *rt, int kind, const char *message) {
  W text = uhs_mk_string(rt,message);
  W ex = uhs_make_node(rt,&uhs_info_exception,2,UHS_MKINT(kind),text,0);
  return uhs_raise(rt,ex);
}

static W uhs_file_failure(UhsRT *rt, int err) {
  int kind = err == ENOENT ? IO_MISSING : err == EACCES ? IO_PERMISSION : IO_OTHER;
  return uhs_io_failure(rt,kind,err ? strerror(err) : "file operation failed");
}

static W uhs_runtime_invoke(UhsRT *rt, int label, W node, int argc, W *argv);

static W uhs_call(UhsRT *rt, int label, W node, int argc, W *argv) {
  W *old_arp = rt->arp;
  int from_thunk = argc == 0;
  for (;;) {
    /* Both generated and builtin entries copy node/argv to their own roots
       before allocating. Saturated tail calls need no intermediate PAP. */
    rt->node = (W *)node;
    rt->arp = argv;
    rt->val = label > 0 && label < 1000
        ? uhs_runtime_invoke(rt, label, node, argc, argv)
        : uhs_invoke(rt, label, node, argc, argv);
    if (!rt->tail_call) break;
    argc = rt->tail_call;
    node = rt->tail_fn;
    if (argc == 1) {
      /* A unary FUN is already saturated. Stay in this trampoline so a
         thunk returning f x can still suspend its final arithmetic in eval.
         Thunks, indirections and PAPs need the general apply path. */
      UhsInfo *info;
      if (!node || UHS_ISIMM(node)) break;
      info = uhs_info_at((W *)node);
      if (info->tag != TAG_FUN || info->arity != 1) break;
      rt->ar[0] = rt->tail_arg;
      rt->tail_arg = 0;
    }
    argv = rt->ar;
    label = (int)uhs_info_at((W *)node)->entry;
    /* Let eval demand the operands iteratively. Only eval enters with zero
       arguments; callers of apply still get the final value as usual. */
    if (from_thunk && uhs_int_op(label)) break;
    rt->tail_call = 0;
    rt->tail_fn = 0;
  }
  rt->arp = old_arp;
  return rt->val;
}

/* Each unfinished arithmetic thunk keeps its update target, tagged opcode,
   right operand and (initially absent) evaluated left operand. All four are
   GC slots. Nested evals use indices: both this array and the heap can move. */
static void uhs_suspend_int(UhsRT *rt, W target, int op, W right) {
  UhsFrame *s = &rt->pending;
  if (s->count == rt->pending_cap) {
    if (s->count > SIZE_MAX / sizeof(W) / 2) uhs_die("arithmetic stack overflow");
    rt->pending_cap = s->count ? 2 * s->count : 64;
    s->slots = (W *)realloc(s->slots, rt->pending_cap * sizeof(W));
    if (!s->slots) uhs_die("out of memory (arithmetic stack)");
  }
  s->slots[s->count++] = target;
  s->slots[s->count++] = UHS_MKINT(op);
  s->slots[s->count++] = right;
  s->slots[s->count++] = 0;
}

/* An exception interrupts all updates since the current task step. Each
   target is already a GC root in uhs_eval; retain its slot, not its address
   in the moving heap. Suspended numeric updates live in pending instead. */
typedef struct UhsUpdate {
  W *target;
  struct UhsUpdate *prev;
} UhsUpdate;

typedef struct UhsTrap {
  jmp_buf jump;
  UhsUpdate *updates;
  UhsRoot *roots;
  UhsFrame *frames;
  size_t pending, stack;
  W *arp, *failure;
} UhsTrap;

static void uhs_failed_update(W target, W failure) {
  W *node = (W *)target;
  node[0] = (W)&uhs_info_rethrow;
  node[1] = failure;
}

static void uhs_unwind(UhsRT *rt, W failure) {
  UhsTrap *trap = rt->trap;
  if (!trap) uhs_die("uncaught exception outside IO");
  *trap->failure = failure;
  /* The C locals are still live here, but won't be after longjmp. No
     allocation or collection is allowed during this walk. */
  while (trap->updates) {
    uhs_failed_update(*trap->updates->target,failure);
    trap->updates = trap->updates->prev;
  }
  while (rt->pending.count > trap->pending) {
    rt->pending.count -= 4;
    uhs_failed_update(rt->pending.slots[rt->pending.count],failure);
  }
  rt->roots = trap->roots;
  rt->frames = trap->frames;
  rt->sp = rt->spBase - trap->stack;
  rt->arp = trap->arp;
  rt->node = NULL;
  rt->val = rt->tail_fn = rt->tail_arg = 0;
  rt->tail_call = 0;
  longjmp(trap->jump,1);
}

W uhs_eval(UhsRT *rt, W v) {
  UhsRoot root;
  UhsFrame *s = &rt->pending;
  size_t base = s->count;
  if (UHS_ISIMM(v)) return v;
  /* A value already in WHNF cannot allocate or need an update frame. */
  if (v) {
    unsigned tag = uhs_info_at((W *)v)->tag;
    if (tag != TAG_THUNK && tag != TAG_IND && tag != TAG_BH) return v;
  }
  uhs_push_root(rt, &root, &v);
  for (;;) {
    W *node;
    UhsInfo *info;
    if (v == 0) uhs_die("attempt to evaluate a null closure");
    node = (W *)v;
    info = UHS_ISIMM(v) ? NULL : uhs_info_at(node);
    if (info && info->tag == TAG_IND) {
      if ((W)node[1] == v) uhs_die("self-referential indirection");
      v = node[1];
    } else if (info && info->tag == TAG_THUNK) {
      W result;
      int label = (int)info->entry;
      if (label == 0) uhs_die("thunk has no entry label");
      UhsTrap *trap = rt->trap;
      UhsUpdate update = { &v, trap ? trap->updates : NULL };
      if (trap) trap->updates = &update;
      node[0] = (W)&uhs_info_bh;
      rt->node = node;
      result = uhs_call(rt, label, v, 0, rt->ar);
      if (rt->tail_call == 2) {
        int op = (int)uhs_info_at((W *)rt->tail_fn)->entry;
        W left = rt->ar[0], right = rt->ar[1];
        rt->tail_call = 0;
        rt->tail_fn = rt->ar[0] = rt->ar[1] = 0;
        if (!UHS_ISIMM(left) || !UHS_ISIMM(right)) {
          uhs_suspend_int(rt, v, op, right);
          if (trap) trap->updates = update.prev;
          v = left;
          continue;
        }
        result = uhs_int_binary(rt, op, left, right);
      } else if (rt->tail_call) {
        W tail_fn = rt->tail_fn;
        W tail_arg = rt->tail_arg;
        rt->tail_call = 0;
        rt->tail_fn = rt->tail_arg = 0;
        result = uhs_apply(rt, tail_fn, tail_arg);
      }
      if (trap) trap->updates = update.prev;
      node = (W *)v;
      node[0] = (W)&uhs_info_ind;
      node[1] = result;
      rt->val = result;
      v = result;
      /* Entries may return another thunk/IND; continue until WHNF. */
    } else if (info == &uhs_info_rethrow) {
      uhs_unwind(rt,node[1]);
    } else if (info && info->tag == TAG_BH) {
      uhs_die("black hole (non-termination or recursive thunk)");
    } else if (s->count > base) {
      W *frame = s->slots + s->count - 4;
      if (!frame[3]) {
        frame[3] = v;
        v = frame[2];
      } else {
        /* May allocate a boxed Int, so reload the target after computing. */
        v = uhs_int_binary(rt, (int)UHS_INTVAL(frame[1]), frame[3], v);
        node = (W *)frame[0];
        node[0] = (W)&uhs_info_ind;
        node[1] = v;
        s->count -= 4;
      }
    } else {
      /* Constructors, FUN, PAP and boxed Double are already in WHNF. */
      break;
    }
  }
  uhs_pop_root(rt, &root);
  return v;
}

static W uhs_make_pap1(UhsRT *rt, W fn, W arg, int held) {
  UhsRoot rf, ra;
  W value;
  W *node;
  W *pap;
  int i;
  uhs_push_root(rt, &rf, &fn);
  uhs_push_root(rt, &ra, &arg);
  value = uhs_alloc(rt, (size_t)held + 2);
  node = (W *)value;
  node[0] = (W)&uhs_info_pap[held];
  if (held == 1) {
    node[1] = fn;
    node[2] = arg;
  } else {
    pap = (W *)fn;
    node[1] = pap[1];
    for (i = 1; i < held; i++) node[i + 1] = pap[i + 1];
    node[held + 1] = arg;
  }
  uhs_pop_root(rt, &ra);
  uhs_pop_root(rt, &rf);
  return value;
}

W uhs_apply(UhsRT *rt, W fn, W arg) {
  UhsRoot rf, ra;
  W result;
  UhsInfo *info;
  int arity;
  uhs_push_root(rt, &rf, &fn);
  uhs_push_root(rt, &ra, &arg);
  for (;;) {
    fn = uhs_eval(rt, fn);
    if (fn == 0 || UHS_ISIMM(fn)) uhs_die("application of a non-function");
    info = uhs_info_at((W *)fn);
    if (info->tag == TAG_FUN) {
      arity = info->arity;
      if (arity < 1 || arity > UHS_MAX_AR) uhs_die("invalid function arity");
      if (arity == 1) {
        rt->ar[0] = arg;
        result = uhs_call(rt, (int)info->entry, fn, 1, rt->ar);
      } else {
        result = uhs_make_pap1(rt, fn, arg, 1);
      }
    } else if (info->tag == TAG_PAP) {
      W original;
      UhsRoot ro;
      W *pap = (W *)fn;
      int held = info->arity;
      int i;
      if (held < 1 || held >= UHS_MAX_AR) uhs_die("invalid PAP arity");
      original = pap[1];
      uhs_push_root(rt, &ro, &original);
      info = uhs_info_at((W *)original);
      if (info->tag != TAG_FUN) uhs_die("PAP does not reference a FUN");
      arity = info->arity;
      if (arity < 1 || arity > UHS_MAX_AR || held >= arity)
        uhs_die("invalid PAP/function arity combination");
      if (held + 1 < arity) {
        result = uhs_make_pap1(rt, fn, arg, held + 1);
      } else {
        pap = (W *)fn;
        for (i = 0; i < held; i++) rt->ar[i] = pap[i + 2];
        rt->ar[held] = arg;
        result = uhs_call(rt, (int)info->entry, original, held + 1, rt->ar);
      }
      uhs_pop_root(rt, &ro);
    } else {
      uhs_die("application of a non-function");
      result = 0;
    }
    if (!rt->tail_call) break;
    fn = rt->tail_fn;
    arg = rt->tail_arg;
    rt->tail_call = 0;
    rt->tail_fn = rt->tail_arg = 0;
  }
  uhs_pop_root(rt, &ra);
  uhs_pop_root(rt, &rf);
  return result;
}

W uhs_call_known(UhsRT *rt, W fn, int argc) {
  UhsInfo *info = uhs_info_at((W *)fn);
  W result;
  if (info->tag != TAG_FUN || info->arity != argc || argc <= 0 || argc > UHS_MAX_AR)
    uhs_die("bad saturated call");
  result = uhs_call(rt, (int)info->entry, fn, argc, rt->ar);
  if (rt->tail_call) {
    W next = rt->tail_fn, arg = rt->tail_arg;
    rt->tail_call = 0;
    rt->tail_fn = rt->tail_arg = 0;
    result = uhs_apply(rt, next, arg);
  }
  return result;
}

/* An indirect call still knows how many arguments the caller supplied.
   Inspect the closure once. If it is saturated, transfer the entire vector
   without building the chain of intermediate partial applications. */
W uhs_apply_many(UhsRT *rt, W fn, int argc, int tail) {
  if (argc < 2 || argc > UHS_MAX_AR) uhs_die("bad indirect argument count");
  /* An evaluated function-valued thunk is common in higher-order loops.
     Follow completed updates without entering the evaluator or touching ar. */
  while (fn && UHS_ISPTR(fn) && uhs_info_at((W *)fn)->tag == TAG_IND) {
    W next = ((W *)fn)[1];
    if (next == fn) uhs_die("self-referential indirection");
    fn = next;
  }
  W fun = fn;
  int held = 0;
  if (fn && UHS_ISPTR(fn)) {
    UhsInfo *info = uhs_info_at((W *)fn);
    if (info->tag == TAG_PAP) {
      held = info->arity;
      fun = ((W *)fn)[1];
      info = uhs_info_at((W *)fun);
    }
    int total = held + argc;
    if (info->tag == TAG_FUN && total <= info->arity && total <= UHS_MAX_AR) {
      if (held) {
        memmove(rt->ar+held,rt->ar,(size_t)argc*sizeof(W));
        memcpy(rt->ar,((W *)fn)+2,(size_t)held*sizeof(W));
      }
      if (total == info->arity) {
        if (!tail) return uhs_call_known(rt,fun,total);
        rt->tail_fn = fun;
        rt->tail_call = total;
        return 0;
      }
      UhsRoot root;
      uhs_push_root(rt,&root,&fun);
      W *pap = (W *)uhs_alloc(rt,(size_t)total+2);
      pap[0] = (W)&uhs_info_pap[total];
      pap[1] = fun;
      memcpy(pap+2,rt->ar,(size_t)total*sizeof(W));
      uhs_pop_root(rt,&root);
      return (W)pap;
    }
  }
  /* Entering a thunk or applying an oversaturated prefix can clobber ar.
     Protect the remaining values, leaving the final call in tail position. */
  W saved[argc];
  memcpy(saved,rt->ar,sizeof saved);
  UhsFrame frame = {rt->frames,saved,(size_t)argc};
  rt->frames = &frame;
  for (int i = 0; i < argc-1; ++i) fn = uhs_apply(rt,fn,saved[i]);
  W last = saved[argc-1];
  rt->frames = frame.next;
  if (!tail) return uhs_apply(rt,fn,last);
  rt->tail_fn = fn;
  rt->tail_arg = last;
  rt->tail_call = 1;
  return 0;
}

static W uhs_schedule(UhsRT *rt, W action);
W uhs_perform_io(UhsRT *rt, W action) { return uhs_schedule(rt, action); }

/* ---------------- builtin value helpers ---------------- */

static int64_t uhs_expect_int(UhsRT *rt, W v) {
  v = uhs_eval(rt, v);
  if (!uhs_is_int_value(v)) uhs_die("expected Int");
  return uhs_int_value(v);
}

static uint32_t uhs_expect_char(UhsRT *rt, W v) {
  v = uhs_eval(rt, v);
  if (!UHS_ISIMM(v) || (v & 3) != 3) uhs_die("expected Char");
  return UHS_CHARVAL(v);
}

static double uhs_expect_double(UhsRT *rt, W v) {
  v = uhs_eval(rt, v);
  if (uhs_is_int_value(v)) return (double)uhs_int_value(v);
  if (v == 0 || UHS_ISIMM(v) || uhs_info_at((W *)v)->tag != TAG_DOUBLE)
    uhs_die("expected Double");
  return uhs_double_val(v);
}

W uhs_bool(int value) { return value ? UHS_TRUE : UHS_FALSE; }

static int64_t uhs_int_add(int64_t a, int64_t b) {
  return uhs_bits_to_i64((uint64_t)a + (uint64_t)b);
}

static int64_t uhs_int_sub(int64_t a, int64_t b) {
  return uhs_bits_to_i64((uint64_t)a - (uint64_t)b);
}

static int64_t uhs_int_mul(int64_t a, int64_t b) {
  return uhs_bits_to_i64((uint64_t)a * (uint64_t)b);
}

/* Both arguments are already in WHNF. No eval (or stack growth) here. */
static W uhs_int_binary(UhsRT *rt, int op, W a, W b) {
  int64_t x, y;
  if (!uhs_is_int_value(a) || !uhs_is_int_value(b)) uhs_die("expected Int");
  x = uhs_int_value(a);
  y = uhs_int_value(b);
  if (op >= L_DIV) return uhs_mk_int(rt,uhs_bits_to_i64(
      uhs_division(x,y,op == L_DIV || op == L_MOD,op == L_MOD || op == L_REM)));
  return uhs_mk_int(rt, op == L_ADD ? uhs_int_add(x, y) :
                        op == L_SUB ? uhs_int_sub(x, y) : uhs_int_mul(x, y));
}

static int64_t uhs_int_neg(int64_t a) {
  return uhs_bits_to_i64(UINT64_C(0) - (uint64_t)a);
}

static int64_t uhs_int_pow(int64_t a, int64_t b) {
  int64_t result = 1;
  if (b < 0) uhs_die("negative exponent for (^)");
  while (b != 0) {
    if (b & 1) result = uhs_int_mul(result, a);
    b >>= 1;
    if (b != 0) a = uhs_int_mul(a, a);
  }
  return result;
}

/* Self-contained general power: no libm is needed by the legacy ABI link. */
static double uhs_log_positive(double x) {
  static const double ln2 = 0.693147180559945309417232121458;
  int exponent = 0;
  double z, term, sum;
  int i;
  while (x >= 1.5) { x *= 0.5; exponent++; }
  while (x < 0.75) { x *= 2.0; exponent--; }
  z = (x - 1.0) / (x + 1.0);
  term = z;
  sum = z;
  for (i = 3; i < 40; i += 2) {
    term *= z * z;
    sum += term / (double)i;
  }
  return 2.0 * sum + (double)exponent * ln2;
}

static double uhs_exp_reduced(double x) {
  static const double ln2 = 0.693147180559945309417232121458;
  int n, i;
  double r, term, sum, scale;
  if (x > 710.0) return DBL_MAX * 2.0;
  if (x < -745.0) return 0.0;
  n = (int)(x / ln2 + (x >= 0.0 ? 0.5 : -0.5));
  r = x - (double)n * ln2;
  term = 1.0;
  sum = 1.0;
  for (i = 1; i <= 24; i++) {
    term *= r / (double)i;
    sum += term;
  }
  scale = sum;
  while (n > 0) { scale *= 2.0; n--; }
  while (n < 0) { scale *= 0.5; n++; }
  return scale;
}

static double uhs_double_pow(double x, double y) {
  int64_t exponent;
  uint64_t n;
  double base, result;
  if (y == 0.0) return 1.0;
  if (x != x || y != y) return 0.0 / 0.0;
  if (x == 1.0) return 1.0;
  if (x > DBL_MAX) return y > 0.0 ? x : 0.0;
  if (y >= -2147483647.0 && y <= 2147483647.0) {
    exponent = (int64_t)y;
    if ((double)exponent == y) {
      base = x;
      result = 1.0;
      if (exponent < 0) {
        n = (uint64_t)(-(exponent + 1)) + 1;
        base = 1.0 / base;
      } else {
        n = (uint64_t)exponent;
      }
      while (n != 0) {
        if (n & 1) result *= base;
        n >>= 1;
        if (n != 0) base *= base;
      }
      return result;
    }
  }
  if (x < 0.0) return 0.0 / 0.0;
  if (x == 0.0) return y > 0.0 ? 0.0 : DBL_MAX * 2.0;
  return uhs_exp_reduced(y * uhs_log_positive(x));
}

/* Integer: immutable large results occupy a traced block. Small results
   reuse Int's representation; the compiler selects Integer arithmetic by
   type, never by waiting until *after* an overflowing machine operation.
   Temporary unsigned magnitudes are little-endian base 2^32 and own their
   storage. No pointers into the moving heap survive a numeric operation. */
typedef struct { size_t n; uint32_t *v; int neg; unsigned slot; } UhsZ;
/* A small non-moving arena for arithmetic scratch space. Operations may
   release inputs out of order; each live magnitude owns one slot. Large
   temporaries and arena exhaustion fall back to independent storage. No
   reference into this arena ever escapes into a persistent Integer. */
enum { UHS_Z_SLOTS = 16, UHS_Z_LIMBS = 32 };
static uint32_t uhs_z_arena[UHS_Z_SLOTS][UHS_Z_LIMBS];
static unsigned uhs_z_busy;

static void uhs_z_free(UhsZ z) {
  if (z.slot) uhs_z_busy &= ~z.slot;
  else free(z.v);
}
static W uhs_buffer(UhsRT *, int64_t, int);

static int uhs_is_big(W a) {
  return a && UHS_ISPTR(a) && uhs_info_at((W *)a) == &uhs_info_integer;
}

static UhsZ uhs_z_alloc(size_t n) {
  if (n > SIZE_MAX / 64 || n > INT64_MAX / 64) uhs_die("Integer too large");
#ifdef UHS_STATS
  ++uhs_limb_requests;
#endif
  if (n <= UHS_Z_LIMBS) {
    for (unsigned i = 0; i < UHS_Z_SLOTS; ++i) {
      unsigned bit = 1u << i;
      if (uhs_z_busy & bit) continue;
      uhs_z_busy |= bit;
      memset(uhs_z_arena[i],0,(n ? n : 1)*sizeof(uint32_t));
      return (UhsZ){n,uhs_z_arena[i],0,bit};
    }
  }
#ifdef UHS_STATS
  ++uhs_limb_mallocs;
#endif
  UhsZ z = {n,calloc(n ? n : 1,sizeof(uint32_t)),0,0};
  if (!z.v) uhs_die("out of memory (Integer)");
  return z;
}

static void uhs_z_trim(UhsZ *a) {
  while (a->n && !a->v[a->n-1]) --a->n;
  if (!a->n) a->neg = 0;
}

static UhsZ uhs_z_value(W a) {
  if (uhs_is_big(a)) {
    UhsBlock *storage = (UhsBlock *)((W *)a)[1];
    UhsZ z = uhs_z_alloc(storage->size/sizeof(uint32_t));
    memcpy(z.v,storage->data,storage->size);
    z.neg = (int)((W *)a)[2];
    return z;
  }
  if (!uhs_is_int_value(a)) uhs_die("expected Integer");
  int64_t i = uhs_int_value(a);
  uint64_t mag = i < 0 ? 0-(uint64_t)i : (uint64_t)i;
  UhsZ z = uhs_z_alloc(2);
  z.v[0] = (uint32_t)mag;
  z.v[1] = (uint32_t)(mag >> 32);
  z.neg = i < 0;
  uhs_z_trim(&z);
  return z;
}

static uint64_t uhs_z_low(UhsZ a) {
  return (a.n ? a.v[0] : 0) | (a.n > 1 ? (uint64_t)a.v[1] << 32 : 0);
}

static W uhs_z_box(UhsRT *rt, UhsZ z) {
  uint64_t low = uhs_z_low(z);
  W result;
  if (z.n <= 2 && low <= (uint64_t)INT64_MAX + z.neg) {
    result = uhs_mk_int(rt,uhs_bits_to_i64(z.neg ? 0-low : low));
  } else {
    result = uhs_buffer(rt,(int64_t)(z.n*sizeof(uint32_t)),0);
    W *node = (W *)result;
    node[0] = (W)&uhs_info_integer;
    node[2] = (W)z.neg;
    memcpy(((UhsBlock *)node[1])->data,z.v,z.n*sizeof(uint32_t));
  }
  uhs_z_free(z);
  return result;
}

static int uhs_mag_cmp(UhsZ a, UhsZ b) {
  if (a.n != b.n) return a.n < b.n ? -1 : 1;
  for (size_t i = a.n; i-- > 0; )
    if (a.v[i] != b.v[i]) return a.v[i] < b.v[i] ? -1 : 1;
  return 0;
}

static int uhs_z_compare(W a, W b) {
  UhsZ x = uhs_z_value(a), y = uhs_z_value(b);
  int r = x.neg != y.neg ? y.neg-x.neg : x.neg ? uhs_mag_cmp(y,x) : uhs_mag_cmp(x,y);
  uhs_z_free(x); uhs_z_free(y);
  return r;
}

static size_t uhs_mag_bits(UhsZ x) {
  if (!x.n) return 0;
  size_t n = 32*(x.n-1);
  for (uint32_t v = x.v[x.n-1]; v; v >>= 1) ++n;
  return n;
}

static UhsZ uhs_mag_shift(UhsZ x, size_t bits) {
  size_t skip = bits/32;
  UhsZ r = uhs_z_alloc(x.n+skip+1);
  uint64_t carry = 0;
  for (size_t i = 0; i < x.n; ++i) {
    carry |= (uint64_t)x.v[i] << (bits%32);
    r.v[i+skip] = (uint32_t)carry;
    carry >>= 32;
  }
  r.v[x.n+skip] = (uint32_t)carry;
  uhs_z_trim(&r);
  return r;
}

/* In place subtraction with |x| >= |y|. */
static void uhs_mag_sub(UhsZ *x, UhsZ y) {
  uint64_t borrow = 0;
  for (size_t i = 0; i < y.n || borrow; ++i) {
    uint64_t d = (uint64_t)x->v[i] - (i < y.n ? y.v[i] : 0) - borrow;
    x->v[i] = (uint32_t)d;
    borrow = d >> 63;
  }
  uhs_z_trim(x);
}

static UhsZ uhs_z_add(UhsZ x, UhsZ y) {
  if (uhs_mag_cmp(x,y) < 0) { UhsZ tmp = x; x = y; y = tmp; }
  UhsZ r = uhs_z_alloc(x.n+1);
  r.neg = x.neg;
  if (x.neg != y.neg) {
    memcpy(r.v,x.v,x.n*sizeof(uint32_t));
    uhs_mag_sub(&r,y);
  } else {
    uint64_t c = 0;
    for (size_t i = 0; i < x.n; ++i) {
      c += (uint64_t)x.v[i] + (i < y.n ? y.v[i] : 0);
      r.v[i] = (uint32_t)c;
      c >>= 32;
    }
    r.v[x.n] = (uint32_t)c;
    uhs_z_trim(&r);
  }
  return r;
}

static UhsZ uhs_z_mul(UhsZ x, UhsZ y) {
  UhsZ r = uhs_z_alloc(x.n+y.n);
  r.neg = x.neg != y.neg;
  for (size_t i = 0; i < x.n; ++i) if (x.v[i]) {
    uint64_t c = 0;
    for (size_t j = 0; j < y.n; ++j) {
      c += (uint64_t)x.v[i]*y.v[j] + r.v[i+j];
      r.v[i+j] = (uint32_t)c;
      c >>= 32;
    }
    r.v[i+y.n] = (uint32_t)c;
  }
  uhs_z_trim(&r);
  return r;
}

static uint32_t uhs_mag_div_word(UhsZ *x, uint32_t d) {
  uint64_t rem = 0;
  for (size_t i = x->n; i-- > 0; ) {
    uint64_t v = (rem << 32) | x->v[i];
    x->v[i] = (uint32_t)(v/d);
    rem = v%d;
  }
  uhs_z_trim(x);
  return (uint32_t)rem;
}

/* Return the magnitude quotient and leave the remainder in x. */
static UhsZ uhs_mag_div(UhsZ *x, UhsZ y) {
  if (!y.n) uhs_die("integer division by zero");
  if (uhs_mag_cmp(*x,y) < 0) return uhs_z_alloc(0);
  if (y.n == 1) {
    UhsZ q = *x;
    q.neg = 0;
    uint32_t rem = uhs_mag_div_word(&q,y.v[0]);
    *x = uhs_z_alloc(1);
    x->v[0] = rem;
    uhs_z_trim(x);
    return q;
  }
  size_t shift = uhs_mag_bits(*x)-uhs_mag_bits(y);
  UhsZ d = uhs_mag_shift(y,shift), q = uhs_z_alloc(shift/32+1);
  for (size_t i = shift+1; i-- > 0; ) {
    if (uhs_mag_cmp(*x,d) >= 0) {
      uhs_mag_sub(x,d);
      q.v[i/32] |= UINT32_C(1) << (i%32);
    }
    if (!x->n) break;
    for (size_t j = 0; j < d.n; ++j)
      d.v[j] = (d.v[j] >> 1) | (j+1 < d.n ? d.v[j+1] << 31 : 0);
    uhs_z_trim(&d);
  }
  uhs_z_free(d);
  uhs_z_trim(&q);
  return q;
}

/* Round the exact ratio once, with the correct quantum for subnormals.
   At most p+1 quotient bits are needed even for very large operands. */
static double uhs_z_ratio(UhsZ x, UhsZ y, int single) {
  if (!y.n) uhs_die("Ratio has zero denominator");
  if (!x.n) return 0.0;
  int neg = x.neg != y.neg;
  int precision = single ? 24 : 53, limit = single ? 128 : 1024;
  int64_t e = (int64_t)uhs_mag_bits(x) - (int64_t)uhs_mag_bits(y);
  if (e > limit) return neg ? -INFINITY : INFINITY;
  if (e < 1-limit-precision) return neg ? -0.0 : 0.0;
  UhsZ aligned = e >= 0 ? uhs_mag_shift(y,(size_t)e) : uhs_mag_shift(x,(size_t)-e);
  if ((e >= 0 ? uhs_mag_cmp(x,aligned) : uhs_mag_cmp(aligned,y)) < 0) --e;
  uhs_z_free(aligned);
  if (e < 2-limit) e = 2-limit;
  int scale = precision-1-(int)e;
  UhsZ a = uhs_mag_shift(x,scale > 0 ? (size_t)scale : 0);
  UhsZ b = uhs_mag_shift(y,scale < 0 ? (size_t)-scale : 0);
  UhsZ q = uhs_mag_div(&a,b), twice = uhs_mag_shift(a,1);
  int cmp = uhs_mag_cmp(twice,b);
  uint64_t n = uhs_z_low(q);
  if (cmp > 0 || (cmp == 0 && (n & 1))) ++n;
  uhs_z_free(a); uhs_z_free(b); uhs_z_free(q); uhs_z_free(twice);
  double value = ldexp((double)n,-scale);
  return neg ? -value : value;
}

static int uhs_checked(int op, int64_t x, int64_t y, int64_t *out) {
  switch (op) {
    case L_ZADD: return uhs_zadd64(x,y,out);
    case L_ZSUB: return uhs_zsub64(x,y,out);
    case L_ZMUL: return uhs_zmul64(x,y,out);
    case L_ZQUOT: case L_ZDIV: case L_ZREM: case L_ZMOD: {
      if (!y || (x == INT64_MIN && y == -1)) return 0;
      int64_t q = x/y, r = x%y;
      if ((op == L_ZDIV || op == L_ZMOD) && r && ((r < 0) != (y < 0))) {
        --q;
        r += y;
      }
      *out = op == L_ZDIV || op == L_ZQUOT ? q : r;
      return 1;
    }
    default: return 0;
  }
}

static W uhs_integer_op(UhsRT *rt, int op, W a, W b) {
  /* Stay in the canonical small representation only when the exact
     mathematical result fits. No signed overflow, even at INT64_MIN. */
  if (uhs_is_int_value(a)) {
    int64_t p = uhs_int_value(a), r;
    if (op == L_ZNARROW || (op == L_ZABS && p >= 0)) return a;
    if ((op == L_ZNEG || op == L_ZABS) && p != INT64_MIN) return uhs_mk_int(rt,-p);
    if (b && uhs_is_int_value(b) && uhs_checked(op,p,uhs_int_value(b),&r))
      return uhs_mk_int(rt,r);
  }
  UhsZ x = uhs_z_value(a);
  if (op == L_ZABS || op == L_ZNEG) {
    x.neg = op == L_ZNEG && x.n && !x.neg;
    return uhs_z_box(rt,x);
  }
  if (op == L_ZNARROW) {
    uint64_t bits = uhs_z_low(x);
    uhs_z_free(x);
    return uhs_mk_int(rt,uhs_bits_to_i64(x.neg ? 0-bits : bits));
  }
  UhsZ y = uhs_z_value(b), r;
  if (op == L_RATIO_D || op == L_RATIO_F) {
    double d = uhs_z_ratio(x,y,op == L_RATIO_F);
    uhs_z_free(x); uhs_z_free(y);
    return op == L_RATIO_F ? uhs_mk_float(rt,(float)d) : uhs_mk_double(rt,d);
  }
  if (op == L_ZPOW) {
    if (y.neg) uhs_die("negative exponent for (^)");
    if (uhs_mag_bits(x) > 1 && (y.n > 2 || uhs_z_low(y) > SIZE_MAX/64)) uhs_die("Integer too large");
    uint64_t count = y.n > 2 ? 2+(y.v[0]&1) : uhs_z_low(y);
    r = uhs_z_value(UHS_MKINT(1));
    while (count) {
      if (count & 1) { UhsZ t = uhs_z_mul(r,x); uhs_z_free(r); r = t; }
      count >>= 1;
      if (count) { UhsZ t = uhs_z_mul(x,x); uhs_z_free(x); x = t; }
    }
  } else if (op == L_ZMUL) r = uhs_z_mul(x,y);
  else if (op == L_ZADD || op == L_ZSUB) {
    if (op == L_ZSUB && y.n) y.neg = !y.neg;
    r = uhs_z_add(x,y);
  } else {
    int sx = x.neg, different = sx != y.neg;
    UhsZ q = uhs_mag_div(&x,y);
    x.neg = sx && x.n;
    q.neg = different && q.n;
    if ((op == L_ZDIV || op == L_ZMOD) && different && x.n) {
      UhsZ minusOne = uhs_z_value(UHS_MKINT(-1));
      UhsZ rounded = uhs_z_add(q,minusOne), residue = uhs_z_add(x,y);
      uhs_z_free(q); uhs_z_free(minusOne); uhs_z_free(x);
      q = rounded; x = residue;
    }
    if (op == L_ZQUOT || op == L_ZDIV) r = q;
    else { r = x; x = q; }
  }
  uhs_z_free(x); uhs_z_free(y);
  return uhs_z_box(rt,r);
}

static int uhs_is_text(W v) {
  if (!v || UHS_ISIMM(v)) return 0;
  UhsInfo *info = uhs_info_at((W *)v);
  return info == &uhs_info_text || info == &uhs_info_bytes;
}

static UhsBlock *uhs_text_data(W v) {
  if (!uhs_is_text(v)) uhs_die("expected Text");
  return (UhsBlock *)((W *)v)[1];
}

static unsigned char *uhs_view_data(W v) { return uhs_text_data(v)->data + ((W *)v)[3]; }
static size_t uhs_view_len(W v) {
  if (!uhs_is_text(v)) uhs_die("expected packed bytes");
  return ((W *)v)[4];
}

/* Both scan directions delimit a lead byte and up to three continuation
   bytes. Use the same scalar checks for unpacking, validation and folds. */
static uint32_t uhs_utf8_scalar(const unsigned char *s, size_t count) {
  unsigned first = s[0];
  uint32_t c;
  if (count == 1 && first < 0x80) return first;
  if (count == 2 && first >= 0xc2 && first < 0xe0) c = first & 31;
  else if (count == 3 && first >= 0xe0 && first < 0xf0) c = first & 15;
  else if (count == 4 && first >= 0xf0 && first <= 0xf4) c = first & 7;
  else { uhs_die("invalid UTF-8 sequence"); return 0; }
  for (size_t i = 1; i < count; ++i) c = (c << 6) | (s[i] & 63);
  if ((count == 3 && c < 0x800) || (count == 4 && c < 0x10000) ||
      c > 0x10ffff || (c >= 0xd800 && c <= 0xdfff)) uhs_die("invalid UTF-8 scalar");
  return c;
}

/* The owner slot must stay rooted across callbacks. Only the block's
   contents have stable addresses, even when the view is a short slice. */
typedef struct {
  const unsigned char *p, *end;
  int bytes;
} UhsPacked;

static UhsPacked uhs_packed_input(UhsRT *rt, W *owner) {
  *owner = uhs_eval(rt,*owner);
  const unsigned char *p = uhs_view_data(*owner);
  UhsPacked input = {p,p + uhs_view_len(*owner),uhs_info_at((W *)*owner) == &uhs_info_bytes};
  return input;
}

static W uhs_packed_next(UhsPacked *input) {
  const unsigned char *s = input->p;
  if (s == input->end) return 0;
  ++input->p;
  if (input->bytes) return UHS_MKINT(*s);
  if (*s < 0x80) return UHS_MKCHAR(*s);
  while (input->p != input->end && input->p - s < 4 && (*input->p & 0xc0) == 0x80) ++input->p;
  return UHS_MKCHAR(uhs_utf8_scalar(s,(size_t)(input->p - s)));
}

/* Test identity once without forcing a possible function thunk. Only byte
   inputs already meet a scalar worker's Int guard. Both arguments are
   rooted slots in the caller for the general allocating callback path. */
static W uhs_reduce_packed(UhsRT *rt, int label, W *fn, W *owner) {
  UhsPacked input = uhs_packed_input(rt,owner);
  int product = label == L_PRODUCT_PACKED, count = label == L_COUNT_PACKED;
  uint64_t acc = product ? 1 : 0;
  if (input.bytes && uhs_byte_maps) {
    for (const UhsByteMap *m = uhs_byte_maps; m->closure; ++m) {
      if ((W)m->closure != *fn || m->predicate != count) continue;
      while (input.p != input.end) {
        uint64_t x = m->apply(rt,*input.p++);
        if (product) acc *= x;
        else acc += count ? x != 0 : x;
      }
      return uhs_mk_int(rt,uhs_bits_to_i64(acc));
    }
  }
  /* Both alphabets fit in nonnegative immediates. For these exact
     conversions the payload is already the mapped machine integer. */
  int code = *fn == (W)uhs_fun_fromEnum || *fn == (input.bytes ? (W)uhs_fun_id : (W)uhs_fun_ord);
  W item;
  while ((item = uhs_packed_next(&input)) != 0) {
    if (count) acc += uhs_expect_bool(rt,uhs_apply(rt,*fn,item));
    else {
      uint64_t x = code ? item >> 2 : uhs_force_bits(rt,uhs_apply(rt,*fn,item));
      acc = product ? acc * x : acc + x;
    }
  }
  return uhs_mk_int(rt,uhs_bits_to_i64(acc));
}

static int uhs_text_cmp(W a, W b) {
  size_t x = uhs_view_len(a), y = uhs_view_len(b);
  int cmp = memcmp(uhs_view_data(a),uhs_view_data(b),x < y ? x : y);
  if (cmp) return cmp < 0 ? -1 : 1;
  return (x > y) - (x < y);
}

/* Compare a lazy String with stable literal data. Only a full comparison
   needs the final spine test. Never enter the first excess head. */
static int uhs_compare_units(UhsRT *rt, W xs, const void *s, size_t n, enum UhsUnits kind, int prefix) {
  UhsRoot root;
  int order;
  uhs_push_root(rt,&root,&xs);
  for (size_t i = 0;; ++i) {
    if (prefix && i == n) { order = 0; break; }
    int tag = uhs_match_tag(rt,&xs);
    if (tag == 3) { order = i == n ? 0 : -1; break; }
    if (tag != 2) uhs_die("comparison: expected String");
    if (i == n) { order = 1; break; }
    W head = ((W *)xs)[1];
    xs = ((W *)xs)[2]; /* keep the tail rooted while entering the head */
    uint32_t x = (head & 3) == 3 ? UHS_CHARVAL(head) : uhs_expect_char(rt,head);
    uint32_t y = kind == UHS_SCALARS ? ((const uint32_t *)s)[i] : ((const unsigned char *)s)[i];
    if (x != y) { order = x < y ? -1 : 1; break; }
  }
  uhs_pop_root(rt,&root);
  return order;
}

int uhs_cmp_string(UhsRT *rt, W xs, const char *s, int prefix) {
  return uhs_compare_units(rt,xs,s,strlen(s),UHS_OCTETS,prefix);
}

int uhs_cmp_chars(UhsRT *rt, W xs, const uint32_t *s, size_t count, int prefix) {
  return uhs_compare_units(rt,xs,s,count,UHS_SCALARS,prefix);
}

static int uhs_compare(UhsRT *rt, W a, W b) {
  UhsRoot ra, rb;
  int result;
  uhs_push_root(rt, &ra, &a);
  uhs_push_root(rt, &rb, &b);
compare_next:
  a = uhs_eval(rt, a);
  b = uhs_eval(rt, b);
  if (uhs_is_big(a) || uhs_is_big(b)) {
    result = uhs_z_compare(a,b);
  } else if (uhs_is_text(a) && uhs_is_text(b)) {
    result = uhs_text_cmp(a,b);
  } else if (uhs_is_int_value(a) && uhs_is_int_value(b)) {
    int64_t x = uhs_int_value(a), y = uhs_int_value(b);
    result = x < y ? -1 : x > y ? 1 : 0;
  } else if (UHS_ISIMM(a) && UHS_ISIMM(b) &&
             (a & 3) == 3 && (b & 3) == 3) {
    uint32_t x = UHS_CHARVAL(a), y = UHS_CHARVAL(b);
    result = x < y ? -1 : x > y ? 1 : 0;
  } else if ((uhs_is_int_value(a) || (UHS_ISPTR(a) && uhs_info_at((W *)a)->tag == TAG_DOUBLE)) &&
             (uhs_is_int_value(b) || (UHS_ISPTR(b) && uhs_info_at((W *)b)->tag == TAG_DOUBLE))) {
    double x = uhs_expect_double(rt,a), y = uhs_expect_double(rt,b);
    if (x < y) result = -1;
    else if (x > y) result = 1;
    else if (x == y) result = 0;
    else result = 2; /* Unordered (NaN). */
  } else if (UHS_ISPTR(a) && UHS_ISPTR(b) && a && b &&
             uhs_info_at((W *)a)->tag <= UHS_MAX_CON_TAG && uhs_info_at((W *)b)->tag <= UHS_MAX_CON_TAG) {
    UhsInfo *ia = uhs_info_at((W *)a), *ib = uhs_info_at((W *)b);
    /* Tags follow declaration order, except for [] (3) and (:) (2).
       Advance equal prefixes in constant stack space and never demand
       later fields after the first difference. */
    if (ia->tag != ib->tag) {
      result = ia->tag == 3 || ib->tag == 3 ? (ia->tag == 3 ? -1 : 1) : (ia->tag < ib->tag ? -1 : 1);
    } else {
      result = 0;
      for (size_t i = 1; i < ia->size && !result; ++i)
        result = uhs_compare(rt,((W *)a)[i],((W *)b)[i]);
      if (ia->size && !result) {
        a = ((W *)a)[ia->size];
        b = ((W *)b)[ia->size];
        goto compare_next;
      }
    }
  } else {
    uhs_die("unsupported comparison");
    result = 0;
  }
  uhs_pop_root(rt, &rb);
  uhs_pop_root(rt, &ra);
  return result;
}

static int uhs_equal(UhsRT *rt, W a, W b) {
  UhsRoot ra, rb;
  int result = 0;
  uhs_push_root(rt, &ra, &a);
  uhs_push_root(rt, &rb, &b);
  for (;;) {
    UhsInfo *ia, *ib;
    a = uhs_eval(rt, a);
    b = uhs_eval(rt, b);
    /* Even a shared Double can be NaN, including inside a shared list. */
    if (a == b && UHS_ISIMM(a)) { result = 1; break; }
    if (uhs_is_big(a) || uhs_is_big(b)) { result = uhs_z_compare(a,b) == 0; break; }
    if (uhs_is_text(a) && uhs_is_text(b)) { result = uhs_text_cmp(a,b) == 0; break; }
    if (uhs_is_int_value(a) && uhs_is_int_value(b)) {
      result = uhs_int_value(a) == uhs_int_value(b);
      break;
    }
    if (UHS_ISIMM(a) || UHS_ISIMM(b) || a == 0 || b == 0) {
      result = 0;
      break;
    }
    ia = uhs_info_at((W *)a);
    ib = uhs_info_at((W *)b);
    if (ia->tag == TAG_DOUBLE && ib->tag == TAG_DOUBLE) {
      result = uhs_double_val(a) == uhs_double_val(b);
      break;
    }
    if (ia->tag != ib->tag) { result = 0; break; }
    if (ia->tag == 3) { result = 1; break; }
    if (ia->tag == 2 && ia->size == 2 && ib->size == 2) {
      W ah = ((W *)a)[1], bh = ((W *)b)[1];
      /* Immediates have unique representations. The recursive entry roots
         its own arguments; reload both tails from our roots afterwards. */
      result = UHS_ISIMM(ah) && UHS_ISIMM(bh) ? ah == bh : uhs_equal(rt,ah,bh);
      if (!result) break;
      a = ((W *)a)[2];
      b = ((W *)b)[2];
      continue;
    }
    if (ia->size == ib->size && ia->tag <= UHS_MAX_CON_TAG) {
      result = 1;
      for (size_t i = 1; i <= ia->size && result; ++i)
        result = uhs_equal(rt, ((W *)a)[i], ((W *)b)[i]);
      break;
    }
    uhs_die("equality supported only for scalars, nullary constructors and lists");
  }
  uhs_pop_root(rt, &rb);
  uhs_pop_root(rt, &ra);
  return result;
}

/* ---------------- lazy list implementations ---------------- */

/* The first cons is known. Only look at direct constructor headers: an
   indirection, suspended tail or black hole ends the run. The bound also
   handles cyclic lists. No source pointer escapes across the reservation. */
static size_t uhs_cons_run(W xs, size_t limit, int *last) {
  size_t n = 1;
  for (;;) {
    xs = ((W *)xs)[2];
    int tag = xs && UHS_ISPTR(xs) ? uhs_info_at((W *)xs)->tag : -1;
    if (tag != 2 || n == limit) {
      *last = tag == 3;
      return n;
    }
    ++n;
  }
}

static W uhs_list_step(UhsRT *rt, UhsInfo *op, W xs, W arg) {
  W s[] = {xs,arg};
  UhsFrame frame = {rt->frames,s,2};
  int append = op == &uhs_info_h_append, map = op == &uhs_info_h_map;
  rt->frames = &frame;
  for (;;) {
    int tag = uhs_match_tag(rt,&s[0]);
    if (tag == 3) {
      rt->frames = frame.next;
      return append ? s[1] : UHS_NIL;
    }
    if (tag != 2) uhs_die(append ? "++: expected list" : map ? "map: expected list" : "filter: expected list");
    if (append || map || uhs_expect_bool(rt,uhs_apply(rt,s[1],((W *)s[0])[1]))) break;
    s[0] = ((W *)s[0])[2];
  }
  /* At most 16 output nodes plus one continuation. Map still delays each
     head independently. Filter must ask its predicate before copying more. */
  int last;
  size_t n = uhs_cons_run(s[0],append ? 16 : map ? 8 : 1,&last);
  size_t stride = map ? 6 : 3;
  W *base = uhs_list_cells(rt,n * (1 + map) + !last);
  /* The reservation can move the whole source. Reload the cursor now,
     then initialize every header and field without another allocation. */
  W cursor = s[0];
  W *p = base;
  for (size_t i = 0; i < n; ++i) {
    W *src = (W *)cursor;
    p[0] = (W)&uhs_info_cons2;
    if (map) {
      p[1] = (W)(p+3);
      p[3] = (W)&uhs_info_h_apply; p[4] = s[1]; p[5] = src[1];
    } else p[1] = src[1];
    cursor = src[2];
    p[2] = last && i+1 == n ? (append ? s[1] : UHS_NIL) : (W)(p+stride);
    p += stride;
  }
  if (!last) {
    p[0] = (W)op;
    p[1] = append ? cursor : s[1];
    p[2] = append ? s[1] : cursor;
  }
  rt->frames = frame.next;
  return (W)base;
}

static W uhs_b_append(UhsRT *rt, W xs, W ys) { return uhs_list_step(rt,&uhs_info_h_append,xs,ys); }
static W uhs_b_map(UhsRT *rt, W f, W xs) { return uhs_list_step(rt,&uhs_info_h_map,xs,f); }
static W uhs_b_filter(UhsRT *rt, W p, W xs) { return uhs_list_step(rt,&uhs_info_h_filter,xs,p); }

static W uhs_b_concat(UhsRT *rt, W xss) {
  UhsRoot rx;
  W result;
  uhs_push_root(rt, &rx, &xss);
  xss = uhs_eval(rt, xss);
  if (xss == 0 || UHS_ISIMM(xss)) { uhs_die("concat: expected list"); result = 0; }
  else if (uhs_info_at((W *)xss)->tag == 3) result = UHS_NIL;
  else if (uhs_info_at((W *)xss)->tag == 2) {
    W xs = ((W *)xss)[1], rest;
    UhsRoot rxs, rr;
    uhs_push_root(rt, &rxs, &xs);
    rest = uhs_make_node(rt, &uhs_info_h_concat, 1, ((W *)xss)[2], 0, 0);
    uhs_push_root(rt, &rr, &rest);
    result = uhs_b_append(rt, xs, rest);
    uhs_pop_root(rt, &rr);
    uhs_pop_root(rt, &rxs);
  } else {
    uhs_die("concat: expected list");
    result = 0;
  }
  uhs_pop_root(rt, &rx);
  return result;
}

static W uhs_b_concatmap(UhsRT *rt, W f, W xs) {
  UhsRoot rf, rx;
  W result;
  uhs_push_root(rt, &rf, &f);
  uhs_push_root(rt, &rx, &xs);
  xs = uhs_eval(rt, xs);
  if (xs == 0 || UHS_ISIMM(xs)) { uhs_die("concatMap: expected list"); result = 0; }
  else if ((uhs_info_at((W *)xs))->tag == 3) result = UHS_NIL;
  else if ((uhs_info_at((W *)xs))->tag == 2) {
    W h = ((W *)xs)[1], first, rest;
    UhsRoot rh, rf_, rr;
    uhs_push_root(rt, &rh, &h);
    first = uhs_make_node(rt, &uhs_info_h_apply, 2, f, h, 0);
    uhs_push_root(rt, &rf_, &first);
    rest = uhs_make_node(rt, &uhs_info_h_concatmap, 2, f, ((W *)xs)[2], 0);
    uhs_push_root(rt, &rr, &rest);
    result = uhs_b_append(rt, first, rest);
    uhs_pop_root(rt, &rr);
    uhs_pop_root(rt, &rf_);
    uhs_pop_root(rt, &rh);
  } else {
    uhs_die("concatMap: expected list");
    result = 0;
  }
  uhs_pop_root(rt, &rx);
  uhs_pop_root(rt, &rf);
  return result;
}

static int uhs_fold_forces_tail(UhsRT *rt, W f) {
  if (!rt->force_last || !f || UHS_ISIMM(f)) return 0;
  UhsInfo *info = uhs_info_at((W *)f);
  int held = 0;
  if (info->tag == TAG_PAP) {
    held = info->arity;
    info = uhs_info_at((W *)((W *)f)[1]);
  }
  return info->tag == TAG_FUN && info->arity == held+2 && info->entry >= 1000 &&
         info->entry-1000 < rt->force_last_count && rt->force_last[info->entry-1000];
}

/* Store the untouched heads as GC roots, then reduce from the right with
   a bounded C stack. This is only called for nonempty spines. */
static W uhs_strict_foldr(UhsRT *rt, W f, W z, W xs) {
  W slots[4] = {f,z,xs,0};
  UhsFrame roots = {rt->frames,slots,4};
  UhsFrame heads = {&roots,NULL,0};
  size_t capacity = 0;
  rt->frames = &heads;
  for (;;) {
    slots[2] = uhs_eval(rt,slots[2]);
    if (UHS_ISIMM(slots[2])) uhs_die("foldr: expected list");
    int tag = uhs_info_at((W *)slots[2])->tag;
    if (tag == 3) break;
    if (tag != 2) uhs_die("foldr: expected list");
    if (heads.count == capacity) {
      if (capacity > SIZE_MAX/sizeof(W)/2) uhs_die("foldr: list too long");
      capacity = capacity ? 2*capacity : 64;
      heads.slots = realloc(heads.slots,capacity*sizeof(W));
      if (!heads.slots) uhs_die("out of memory (foldr)");
    }
    heads.slots[heads.count++] = ((W *)slots[2])[1];
    slots[2] = ((W *)slots[2])[2];
  }
  while (heads.count) {
    slots[1] = uhs_eval(rt,slots[1]);
    slots[3] = uhs_apply(rt,slots[0],heads.slots[--heads.count]);
    slots[1] = uhs_apply(rt,slots[3],slots[1]);
  }
  rt->frames = roots.next;
  free(heads.slots);
  return slots[1];
}

static W uhs_b_foldr(UhsRT *rt, W f, W z, W xs) {
  UhsRoot rf, rz, rx;
  W result;
  uhs_push_root(rt, &rf, &f);
  uhs_push_root(rt, &rz, &z);
  uhs_push_root(rt, &rx, &xs);
  /* These exact closures are associative and strict in both operands. A
     lazy or unknown reducer still gets a shared thunk for the recursive call. */
  if (f == (W)uhs_fun_add || f == (W)uhs_fun_mul) {
    int add = f == (W)uhs_fun_add;
    int64_t acc = add ? 0 : 1;
    for (;;) {
      int64_t x;
      xs = uhs_eval(rt, xs);
      if (UHS_ISIMM(xs)) uhs_die("foldr: expected list");
      if (uhs_info_at((W *)xs)->tag == 3) break;
      if (uhs_info_at((W *)xs)->tag != 2) uhs_die("foldr: expected list");
      x = uhs_expect_int(rt, ((W *)xs)[1]);
      acc = add ? uhs_int_add(acc, x) : uhs_int_mul(acc, x);
      xs = ((W *)xs)[2];
    }
    result = uhs_mk_int(rt, add ? uhs_int_add(acc, uhs_expect_int(rt, z))
                                : uhs_int_mul(acc, uhs_expect_int(rt, z)));
    uhs_pop_root(rt, &rx);
    uhs_pop_root(rt, &rz);
    uhs_pop_root(rt, &rf);
    return result;
  }
  xs = uhs_eval(rt, xs);
  if (xs == 0 || UHS_ISIMM(xs)) { uhs_die("foldr: expected list"); result = 0; }
  else if ((uhs_info_at((W *)xs))->tag == 3) result = z;
  else if ((uhs_info_at((W *)xs))->tag == 2) {
    f = uhs_eval(rt,f);
    if (uhs_fold_forces_tail(rt,f)) {
      result = uhs_strict_foldr(rt,f,z,xs);
      uhs_pop_root(rt,&rx);
      uhs_pop_root(rt,&rz);
      uhs_pop_root(rt,&rf);
      return result;
    }
    W h = ((W *)xs)[1], rest, partial;
    UhsRoot rh, rr, rp;
    uhs_push_root(rt, &rh, &h);
    rest = uhs_make_node(rt, &uhs_info_h_foldr, 3, f, z, ((W *)xs)[2]);
    uhs_push_root(rt, &rr, &rest);
    partial = uhs_apply(rt, f, h);
    uhs_push_root(rt, &rp, &partial);
    result = uhs_apply(rt, partial, rest);
    uhs_pop_root(rt, &rp);
    uhs_pop_root(rt, &rr);
    uhs_pop_root(rt, &rh);
  } else {
    uhs_die("foldr: expected list");
    result = 0;
  }
  uhs_pop_root(rt, &rx);
  uhs_pop_root(rt, &rz);
  uhs_pop_root(rt, &rf);
  return result;
}

static W uhs_b_andor(UhsRT *rt, W xs, int is_and) {
  UhsRoot rx;
  W result;
  uhs_push_root(rt, &rx, &xs);
  for (;;) {
    UhsInfo *info;
    xs = uhs_eval(rt, xs);
    if (xs == 0 || UHS_ISIMM(xs)) uhs_die("and/or: expected list");
    info = uhs_info_at((W *)xs);
    if (info->tag == 3) { result = uhs_bool(is_and); break; }
    if (info->tag != 2) uhs_die("and/or: expected list");
    {
      int value = uhs_expect_bool(rt, ((W *)xs)[1]);
      if (value != is_and) { result = uhs_bool(value); break; }
      xs = ((W *)xs)[2];
    }
  }
  uhs_pop_root(rt, &rx);
  return result;
}

/* A strict update need not demand either operand. Keep the mapped item
   delayed and the initial seed untouched until the step itself needs it.
   A failed filter does not run the step. Neither case enters the next
   input until the current update has finished. */
static W uhs_fold_input(UhsRT *rt, W *argv, int label) {
  W s[] = {argv[0],argv[1],argv[2],argv[3],0};
  UhsFrame frame = {rt->frames,s,5};
  const UhsFoldStep *step = NULL;
  int op = 0;
  int filter = label == L_FOLD_FILTER || label == L_FILTER_PACKED;
  int map = !filter && s[2] != (W)uhs_fun_id;
  UhsPacked input = {0};
  uint64_t acc = 0;
  int first = 1;
  rt->frames = &frame;
  if (argv == rt->ar) rt->ar[3] = 0;
  if (label == L_FOLD_PACKED || label == L_FILTER_PACKED) input = uhs_packed_input(rt,&s[3]);
  for (;;) {
    if (input.p) {
      s[4] = uhs_packed_next(&input);
      if (!s[4]) break;
    } else {
      int tag = uhs_match_tag(rt,&s[3]);
      if (tag == 3) break;
      if (tag != 2) uhs_die("fold: expected list");
      s[4] = ((W *)s[3])[1];
      s[3] = ((W *)s[3])[2];
    }
    if (filter) {
      if (!uhs_expect_bool(rt,uhs_apply(rt,s[2],s[4]))) continue;
    }
    if (first) {
      /* Only the first accepted item demands the step. Machine arithmetic
         demands the accumulator first. Overloaded operations do not have
         these closure identities and keep their ordinary calling convention. */
      s[0] = uhs_eval(rt,s[0]);
      if (s[0] == (W)uhs_fun_add) op = L_ADD;
      else if (s[0] == (W)uhs_fun_sub) op = L_SUB;
      else if (s[0] == (W)uhs_fun_mul) op = L_MUL;
      else if (uhs_fold_steps) {
        step = uhs_fold_steps;
        while (step->closure && (W)step->closure != s[0]) ++step;
        if (!step->closure) step = NULL;
      }
    }
    if (step || op) {
      int item_first = step && step->item_first;
      if (first && !item_first) acc = uhs_force_bits(rt,s[1]);
      uint64_t item;
      if (map && (s[4] & 3) == 3 && (s[2] == (W)uhs_fun_fromEnum || s[2] == (W)uhs_fun_ord))
        item = UHS_CHARVAL(s[4]);
      else {
        if (map) s[4] = uhs_apply(rt,s[2],s[4]);
        item = uhs_force_bits(rt,s[4]);
      }
      if (first && item_first) acc = uhs_force_bits(rt,s[1]);
      if (step) acc = step->apply(rt,acc,item);
      else acc = op == L_ADD ? acc + item : op == L_SUB ? acc - item : acc * item;
    } else {
      if (map) s[4] = uhs_defer(rt,s[2],s[4],0);
      rt->ar[0] = s[1]; rt->ar[1] = s[4];
      s[1] = uhs_eval(rt,uhs_apply_many(rt,s[0],2,0));
    }
    first = 0;
  }
  rt->frames = frame.next;
  return step || op ? uhs_mk_int(rt,uhs_bits_to_i64(acc)) : s[1];
}

/* Write backwards from a one-past pointer. Even INT64_MIN fits in 20
   bytes including the sign; take its magnitude in unsigned arithmetic. */
static char *uhs_decimal(char *end, int64_t n) {
  uint64_t m = n < 0 ? 0-(uint64_t)n : (uint64_t)n;
  do { *--end = (char)('0'+m%10); m /= 10; } while (m);
  if (n < 0) *--end = '-';
  return end;
}

/* Stream a flat map and/or filter into a counter. Only the predicate may
   force elements. Keep cursors in the frame across user calls and GC. */
static W uhs_count(UhsRT *rt, W pred, W mapper, W xs) {
  W s[] = {pred,mapper,xs,0};
  UhsFrame frame = {rt->frames,s,4};
  uint64_t count = 0;
  rt->frames = &frame;
  for (;;) {
    s[2] = uhs_eval(rt,s[2]);
    if (uhs_info_at((W *)s[2])->tag == 3) break;
    W x = ((W *)s[2])[1];
    s[2] = ((W *)s[2])[2];
    if (s[1] == (W)uhs_fun_show && uhs_is_int_value(x)) {
      char digits[20], *end = digits + sizeof digits;
      char *p = uhs_decimal(end,uhs_int_value(x));
      if (!s[0]) count += (size_t)(end-p);
      else while (p != end) {
        W ch = UHS_MKCHAR(*p++);
        count += uhs_expect_bool(rt,uhs_apply(rt,s[0],ch));
      }
    } else if (!s[1]) {
      count += uhs_expect_bool(rt,uhs_apply(rt,s[0],x));
    } else {
      s[3] = uhs_apply(rt,s[1],x);
      for (;;) {
        s[3] = uhs_eval(rt,s[3]);
        if (uhs_info_at((W *)s[3])->tag == 3) break;
        if (!s[0] || uhs_expect_bool(rt,uhs_apply(rt,s[0],((W *)s[3])[1]))) ++count;
        s[3] = ((W *)s[3])[2];
      }
    }
  }
  rt->frames = frame.next;
  return uhs_mk_int(rt,uhs_bits_to_i64(count));
}

static W uhs_b_reverse(UhsRT *rt, W xs) {
  UhsRoot rx, ra;
  W acc = UHS_NIL;
  uhs_push_root(rt, &rx, &xs);
  uhs_push_root(rt, &ra, &acc);
  for (;;) {
    UhsInfo *info;
    xs = uhs_eval(rt, xs);
    if (xs == 0 || UHS_ISIMM(xs)) uhs_die("reverse: expected list");
    info = uhs_info_at((W *)xs);
    if (info->tag == 3) break;
    if (info->tag != 2) uhs_die("reverse: expected list");
    int last;
    size_t n = uhs_cons_run(xs,256,&last);
    W *p = uhs_list_cells(rt,n);
    for (size_t i = 0; i < n; ++i) {
      p[0] = (W)&uhs_info_cons2;
      p[1] = ((W *)xs)[1];
      p[2] = acc;
      acc = (W)p;
      xs = ((W *)xs)[2];
      p += 3;
    }
    if (last) break;
  }
  uhs_pop_root(rt, &ra);
  uhs_pop_root(rt, &rx);
  return acc;
}

/* ---------------- lazy numeric/character enumerations ---------------- */

static int uhs_is_char_value(W value) {
  return UHS_ISIMM(value) && (value & 3) == 3;
}

static int uhs_enum_kind(W value) {
  if (uhs_is_int_value(value)) return 1;
  if (uhs_is_char_value(value)) return 2;
  return 0;
}

static int64_t uhs_enum_code(W value) {
  return uhs_is_int_value(value) ? uhs_int_value(value)
                                 : (int64_t)UHS_CHARVAL(value);
}

static W uhs_b_enum(UhsRT *rt, int label, W a, W b, W c) {
  W s[] = {a,b,c,0};
  UhsFrame frame = {rt->frames,s,4};
  UhsInfo *tail = NULL;
  int stepped = label == L_ENUMFROMTHEN || label == L_ENUMFROMTHENTO ||
                label == L_H_ENUMFROMTHEN || label == L_H_ENUMFROMTHENTO;
  int bounded = label == L_ENUMFROMTO || label == L_ENUMFROMTHENTO ||
                label == L_H_ENUMFROMTO || label == L_H_ENUMFROMTHENTO;
  int descending = 0, kind;
  int64_t here, bound;
  uint64_t step = 1, remaining;
  rt->frames = &frame;
  s[0] = uhs_eval(rt,s[0]);
  kind = uhs_enum_kind(s[0]);
  if (kind == 0) uhs_die("enum: expected Int or Char");
  here = uhs_enum_code(s[0]);
  if (stepped) {
    s[1] = uhs_eval(rt,s[1]);
    if (uhs_enum_kind(s[1]) != kind) uhs_die("enum: step type mismatch");
    int64_t second = uhs_enum_code(s[1]);
    descending = second < here;
    step = descending ? (uint64_t)here - (uint64_t)second
                      : (uint64_t)second - (uint64_t)here;
  }
  if (bounded) {
    s[2] = uhs_eval(rt, stepped ? s[2] : s[1]);
    if (uhs_enum_kind(s[2]) != kind) uhs_die("enum: bound type mismatch");
    bound = uhs_enum_code(s[2]);
  } else bound = kind == 1 ? (descending ? INT64_MIN : INT64_MAX)
                           : (descending ? 0 : 0x10ffff);
  if (descending ? here < bound : here > bound) {
    rt->frames = frame.next;
    return UHS_NIL;
  }
  /* Unsigned distances represent even maxBound - minBound exactly. Keep
     the tail payload in s[1..3] across boxing and the final allocation. */
  remaining = descending ? (uint64_t)here - (uint64_t)bound
                         : (uint64_t)bound - (uint64_t)here;
  if (step <= remaining) {
    if (!stepped) {
      s[1] = kind == 1 ? uhs_mk_int(rt,here+1) : UHS_MKCHAR(here+1);
      tail = bounded ? &uhs_info_h_enumfromto : &uhs_info_h_enumfrom;
    } else if (step > remaining - step) {
      s[2] = UHS_NIL;
      tail = &uhs_info_cons2;
    } else {
      uint64_t delta = descending ? 0 - step : step;
      int64_t next = uhs_bits_to_i64((uint64_t)here + delta + delta);
      s[3] = s[2];
      s[2] = kind == 1 ? uhs_mk_int(rt,next) : UHS_MKCHAR(next);
      tail = bounded ? &uhs_info_h_enumfromthento : &uhs_info_h_enumfromthen;
    }
  }
  W *p = uhs_list_space(rt,tail ? 1+tail->size : 0,tail != NULL);
  p[1] = s[0];
  p[2] = tail ? (W)(p+3) : UHS_NIL;
  if (tail) {
    p[3] = (W)tail;
    memcpy(p+4,s+1,tail->size * sizeof(W));
  }
  rt->frames = frame.next;
  return (W)p;
}

/* ---------------- show, strings and delayed IO helpers ---------------- */

typedef struct UhsBuf {
  char *data;
  size_t size;
  size_t capacity;
} UhsBuf;

static void uhs_buf_need(UhsBuf *buf, size_t extra) {
  size_t needed;
  if (extra > SIZE_MAX - buf->size - 1) uhs_die("string too large");
  needed = buf->size + extra + 1;
  if (needed > buf->capacity) {
    size_t capacity = buf->capacity ? buf->capacity : 64;
    char *data;
    while (capacity < needed) {
      if (capacity > (size_t)-1 / 2) uhs_die("string too large");
      capacity *= 2;
    }
    data = (char *)realloc(buf->data, capacity);
    if (!data) uhs_die("out of memory (string)");
    buf->data = data;
    buf->capacity = capacity;
  }
}

static void uhs_buf_char(UhsBuf *buf, char c) {
  uhs_buf_need(buf, 1);
  buf->data[buf->size++] = c;
  buf->data[buf->size] = 0;
}

static void uhs_buf_data(UhsBuf *buf, const char *s, size_t n) {
  uhs_buf_need(buf, n);
  memcpy(buf->data + buf->size, s, n);
  buf->size += n;
  buf->data[buf->size] = 0;
}

static void uhs_buf_str(UhsBuf *buf, const char *s) {
  uhs_buf_data(buf, s, strlen(s));
}

static void uhs_buf_utf8(UhsBuf *buf, uint32_t c) {
  if (c < 0x80) uhs_buf_char(buf, (char)c);
  else if (c < 0x800) {
    uhs_buf_char(buf, (char)(0xc0 | (c >> 6)));
    uhs_buf_char(buf, (char)(0x80 | (c & 63)));
  } else if (c < 0x10000) {
    uhs_buf_char(buf, (char)(0xe0 | (c >> 12)));
    uhs_buf_char(buf, (char)(0x80 | ((c >> 6) & 63)));
    uhs_buf_char(buf, (char)(0x80 | (c & 63)));
  } else {
    uhs_buf_char(buf, (char)(0xf0 | (c >> 18)));
    uhs_buf_char(buf, (char)(0x80 | ((c >> 12) & 63)));
    uhs_buf_char(buf, (char)(0x80 | ((c >> 6) & 63)));
    uhs_buf_char(buf, (char)(0x80 | (c & 63)));
  }
}

static void uhs_buf_escaped_char(UhsBuf *buf, uint32_t c, int string_context) {
  static const char *const controls[] = {
    "NUL","SOH","STX","ETX","EOT","ENQ","ACK","a","b","t","n","v","f","r","SO","SI",
    "DLE","DC1","DC2","DC3","DC4","NAK","SYN","ETB","CAN","EM","SUB","ESC","FS","GS","RS","US"
  };
  const char *escape = 0;
  if (c < 32 || c == 127) {
    uhs_buf_char(buf,'\\');
    uhs_buf_str(buf,c == 127 ? "DEL" : controls[c]);
    return;
  }
  switch (c) {
    case '\\': escape = "\\\\"; break;
    case '\'': if (!string_context) escape = "\\'"; break;
    case '"': if (string_context) escape = "\\\""; break;
    default: break;
  }
  if (escape) uhs_buf_str(buf, escape);
  else if (c >= 32 && c < 127) uhs_buf_char(buf, (char)c);
  else {
    char digits[20], *end = digits + sizeof digits;
    char *p = uhs_decimal(end,c);
    uhs_buf_char(buf,'\\');
    uhs_buf_data(buf,p,(size_t)(end-p));
  }
}

enum { UHS_ESCAPED = 1, UHS_PACK_TEXT };
static size_t uhs_b_string_bytes(UhsRT *rt, W value, UhsBuf *buf, int mode) {
  UhsRoot root;
  uint32_t previous = 0;
  int escaped = mode == UHS_ESCAPED;
  size_t count = 0;
  uhs_push_root(rt, &root, &value);
  if (escaped) uhs_buf_char(buf, '"');
  for (;;) {
    UhsInfo *info;
    value = uhs_eval(rt, value);
    if (value == 0 || UHS_ISIMM(value)) uhs_die("expected String");
    info = uhs_info_at((W *)value);
    if (info->tag == 3) break;
    if (info->tag != 2) uhs_die("expected String");
    {
      uint32_t c = uhs_expect_char(rt, ((W *)value)[1]);
      ++count;
      /* Char ranges can cross the surrogate interval. Text.pack replaces
         those values, so its cached count always describes valid UTF-8. */
      if (mode == UHS_PACK_TEXT && c >= 0xd800 && c <= 0xdfff) c = 0xfffd;
      if (escaped) {
        if ((previous > 127 && c >= '0' && c <= '9') || (previous == 14 && c == 'H'))
          uhs_buf_str(buf,"\\&");
        uhs_buf_escaped_char(buf, c, 1);
        previous = c;
      } else uhs_buf_utf8(buf, c);
      value = ((W *)value)[2];
    }
  }
  if (escaped) uhs_buf_char(buf, '"');
  uhs_pop_root(rt, &root);
  return count;
}

/* Decode a length-delimited sequence. Read backwards to build the list in
   one pass. The byte storage is stable while its owner is in the root set. */
static W uhs_utf8_decode(UhsRT *rt, const unsigned char *bytes, size_t end, size_t *length) {
  W result = UHS_NIL;
  while (end) {
    size_t start = end - 1;
    while (start && end - start < 4 && (bytes[start] & 0xc0) == 0x80) --start;
    uint32_t c = uhs_utf8_scalar(bytes+start,end-start);
    if (length) ++*length;
    else result = uhs_mk_cons(rt,UHS_MKCHAR(c),result);
    end = start;
  }
  return result;
}

static W uhs_utf8_list(UhsRT *rt, const unsigned char *bytes, size_t end) {
  return uhs_utf8_decode(rt,bytes,end,NULL);
}

int uhs_callback_string(int handle, const char *utf8) {
  UhsCallback *c = uhs_callbacks;
  while (c && c->id != handle) c = c->next;
  if (!c || !utf8) return 0;
  UhsRT *rt = c->rt;
  /* The UTF-8 conversion can collect and the action can release its own
     registration. Re-read the closure after conversion; don't use c later. */
  W text = uhs_utf8_list(rt,(const unsigned char *)utf8,strlen(utf8));
  W action = uhs_apply(rt,c->fn,text);
  (void)uhs_perform_io(rt,action);
  return 1;
}

static W uhs_text_list(UhsRT *rt, W value) {
  const unsigned char *data = uhs_view_data(value);
  size_t len = uhs_view_len(value);
  if (uhs_info_at((W *)value) == &uhs_info_bytes)
    return uhs_prepend_units(rt,data,len,UHS_OCTETS,UHS_NIL);
  return uhs_utf8_list(rt,data,len);
}

/* Produce the shortest round-tripping precision offered by libc, then use
   Haskell's exponent thresholds instead of printf's precision-dependent %g. */
static void uhs_show_double(UhsBuf *out, double d, int single) {
  char text[64], digits[20], exptext[24];
  if (isnan(d)) { uhs_buf_str(out,"NaN"); return; }
  if (signbit(d)) { uhs_buf_char(out,'-'); d = -d; }
  if (isinf(d)) { uhs_buf_str(out,"Infinity"); return; }
  if (d == 0) { uhs_buf_str(out,"0.0"); return; }
  for (int i = 0; i <= 16; ++i) {
    snprintf(text,sizeof text,"%.*e",i,d);
    if (single ? strtof(text,NULL) == (float)d : strtod(text,NULL) == d) break;
  }
  int n = 0;
  const char *p = text;
  while (*p && *p != 'e' && *p != 'E') {
    if (*p != '.') digits[n++] = *p;
    ++p;
  }
  if (!*p || !n) uhs_die("cannot format Double");
  int exponent = atoi(p+1);
  if (exponent < -1 || exponent >= 7) {
    uhs_buf_char(out,digits[0]);
    uhs_buf_char(out,'.');
    if (n > 1) uhs_buf_data(out,digits+1,(size_t)n-1);
    else uhs_buf_char(out,'0');
    snprintf(exptext,sizeof exptext,"e%d",exponent);
    uhs_buf_str(out,exptext);
  } else {
    if (exponent == -1) uhs_buf_char(out,'0');
    for (int i = 0; i <= exponent; ++i) uhs_buf_char(out,i < n ? digits[i] : '0');
    uhs_buf_char(out,'.');
    if (n <= exponent+1) uhs_buf_char(out,'0');
    for (int i = exponent+1; i < n; ++i) uhs_buf_char(out,digits[i]);
  }
}

/* Single-digit tuple arities retain the compact encoding; wider ones use
   tN: so a nested descriptor cannot consume the following field's shape. */
static int uhs_tuple_shape(const char **cursor) {
  const char *p = *cursor;
  if (!p) return 0;
  if (*p >= '2' && *p <= '9') { *cursor = p+1; return *p-'0'; }
  if (*p++ != 't') return 0;
  int n = 0;
  while (*p >= '0' && *p <= '9') {
    n = n*10 + *p++ - '0';
    if (n > UHS_MAX_AR) uhs_die("invalid tuple shape");
  }
  if (*p != ':' || n < 2) uhs_die("invalid tuple shape");
  *cursor = p+1;
  return n;
}

static const char *uhs_skip_shape(const char *shape) {
  if (!shape || !*shape) return NULL;
  int count = uhs_tuple_shape(&shape);
  if (!count) count = *shape++ == 'l' ? 1 : 0;
  while (count--) shape = uhs_skip_shape(shape);
  return shape;
}

static void uhs_render(UhsRT *rt, W value, UhsBuf *out, const char *shape) {
  UhsRoot root;
  UhsBuf buf = *out;
  uhs_push_root(rt, &root, &value);
  value = uhs_eval(rt, value);
  if (uhs_is_big(value)) {
    UhsZ z = uhs_z_value(value);
    if (z.neg) uhs_buf_char(&buf,'-');
    size_t start = buf.size;
    while (z.n) uhs_buf_char(&buf,(char)('0'+uhs_mag_div_word(&z,10)));
    for (size_t i = start, j = buf.size-1; i < j; ++i,--j) {
      char tmp = buf.data[i]; buf.data[i] = buf.data[j]; buf.data[j] = tmp;
    }
    uhs_z_free(z);
  } else if (uhs_is_int_value(value)) {
    char digits[20], *end = digits + sizeof digits;
    char *p = uhs_decimal(end,uhs_int_value(value));
    uhs_buf_data(&buf,p,(size_t)(end-p));
  } else if (UHS_ISIMM(value)) {
    uhs_buf_char(&buf, '\'');
    uhs_buf_escaped_char(&buf, UHS_CHARVAL(value), 0);
    uhs_buf_char(&buf, '\'');
  } else if (value != 0 && uhs_info_at((W *)value)->tag == TAG_DOUBLE) {
    uhs_show_double(&buf,uhs_double_val(value),uhs_single(value));
  } else if (value && uhs_info_at((W *)value) == &uhs_info_typed) {
    value = uhs_eval(rt,((W *)value)[2]);
    uhs_b_string_bytes(rt,((W *)value)[1],&buf,0);
  } else if (value && uhs_info_at((W *)value) == &uhs_info_exception) {
    int user = UHS_INTVAL(((W *)value)[1]) == IO_USER;
    if (user) uhs_buf_str(&buf,"user error (");
    uhs_b_string_bytes(rt,((W *)value)[2],&buf,0);
    if (user) uhs_buf_char(&buf,')');
  } else if (uhs_is_text(value)) {
    value = uhs_text_list(rt,value);
    uhs_b_string_bytes(rt,value,&buf,UHS_ESCAPED);
  } else if (value != 0 && (uhs_info_at((W *)value))->tag == 4) {
    uhs_buf_str(&buf, "False");
  } else if (value != 0 && (uhs_info_at((W *)value))->tag == 5) {
    uhs_buf_str(&buf, "True");
  } else if (value != 0 && (uhs_info_at((W *)value))->tag == 6) {
    uhs_buf_str(&buf, "()");
  } else if (value != 0 && ((uhs_info_at((W *)value))->tag == 2 ||
                            (uhs_info_at((W *)value))->tag == 3)) {
    int empty = uhs_info_at((W *)value)->tag == 3;
    if ((shape && *shape == 's') || (!empty && (!shape || *shape != 'l') &&
        uhs_is_char_value(uhs_eval(rt, ((W *)value)[1])))) {
      uhs_b_string_bytes(rt,value,&buf,UHS_ESCAPED);
    } else {
      uhs_buf_char(&buf, '[');
      while (!empty) {
        uhs_render(rt,((W *)value)[1],&buf,shape && *shape == 'l' ? shape+1 : NULL);
        value = uhs_eval(rt, ((W *)value)[2]);
        empty = uhs_info_at((W *)value)->tag == 3;
        if (!empty) uhs_buf_char(&buf, ',');
      }
      uhs_buf_char(&buf, ']');
    }
  } else if (value && uhs_info_at((W *)value)->tag <= UHS_MAX_CON_TAG &&
             uhs_info_at((W *)value)->name[0] == '(') {
    size_t size = uhs_info_at((W *)value)->size;
    const char *field = shape;
    if (!uhs_tuple_shape(&field)) field = NULL;
    uhs_buf_char(&buf,'(');
    for (size_t i = 1; i <= size; ++i) {
      if (i > 1) uhs_buf_char(&buf,',');
      uhs_render(rt,((W *)value)[i],&buf,field);
      field = uhs_skip_shape(field);
    }
    uhs_buf_char(&buf,')');
  } else {
    uhs_die("show: unsupported value");
  }
  uhs_pop_root(rt, &root);
  *out = buf;
}

/* A zero tail requests only the size. Otherwise the tail is a lazy list
   which can move while the value (including nested fields) is rendered. */
static W uhs_show_as(UhsRT *rt, W value, const char *shape, W tail) {
  UhsRoot root;
  uhs_push_root(rt,&root,&tail);
  value = uhs_eval(rt,value);
  char digits[20], *end = digits + sizeof digits;
  UhsBuf buf = {0,0,0};
  const char *text;
  size_t len;
  if (uhs_is_int_value(value)) {
    text = uhs_decimal(end,uhs_int_value(value));
    len = (size_t)(end-text);
  } else {
    uhs_render(rt,value,&buf,shape);
    text = buf.data ? buf.data : "";
    len = strlen(text);
  }
  W result = tail ? uhs_prepend_units(rt,text,len,UHS_OCTETS,tail)
                  : uhs_mk_int(rt,uhs_bits_to_i64(len));
  uhs_pop_root(rt,&root);
  if (buf.data) free(buf.data);
  return result;
}

static W uhs_b_show(UhsRT *rt, W value) { return uhs_show_as(rt,value,NULL,UHS_NIL); }

static void uhs_output_string(UhsRT *rt, W value) {
  UhsRoot root;
  uhs_push_root(rt, &root, &value);
  for (;;) {
    UhsInfo *info;
    value = uhs_eval(rt, value);
    if (value == 0 || UHS_ISIMM(value)) uhs_die("output: expected String");
    info = uhs_info_at((W *)value);
    if (info->tag == 3) break;
    if (info->tag != 2) uhs_die("output: expected String");
    uhs_print_char(uhs_expect_char(rt, ((W *)value)[1]));
    value = ((W *)value)[2];
  }
  uhs_pop_root(rt, &root);
}

static W uhs_io_getline(UhsRT *rt) {
  W reversed = UHS_NIL;
  UhsRoot root;
  int64_t c;
  int any = 0;
  uhs_push_root(rt, &root, &reversed);
  while ((c = uhs_read_char()) != '\n') {
    if (c < 0) {
      if (!any) uhs_die("getLine: end of file");
      break;
    }
    any = 1;
    reversed = uhs_mk_cons(rt, UHS_MKCHAR(c), reversed);
  }
  reversed = uhs_b_reverse(rt, reversed);
  uhs_pop_root(rt, &root);
  return reversed;
}

/* Compiler host seam. Decode source as UTF-8 and drain generated C in
   chunks, rather than converting the whole output to a second buffer. */
static int64_t uhs_read_scalar(FILE *stream);
static int64_t uhs_decode_scalar(FILE *stream);

static W uhs_host_read(UhsRT *rt, const char *path) {
  FILE *file = fopen(path, "rb");
  W result = UHS_NIL;
  uint32_t *chars = NULL;
  size_t count = 0, cap = 0;
  int64_t c;
  if (!file) uhs_die("cannot open input file");
  while ((c = uhs_read_scalar(file)) >= 0) {
    if (count == cap) {
      if (cap >= SIZE_MAX / sizeof(*chars) / 2) uhs_die("input too large");
      cap = cap ? cap * 2 : 4096;
      chars = (uint32_t *)realloc(chars, cap * sizeof(*chars));
      if (!chars) uhs_die("out of memory (file input)");
    }
    chars[count++] = (uint32_t)c;
  }
  if (fclose(file)) uhs_die("input close failed");
  result = uhs_mk_chars(rt, chars, count);
  free(chars);
  return result;
}

static int uhs_write_text(UhsRT *rt, UhsStream *stream, W text) {
  UhsRoot root;
  UhsBuf buf = {0,0,0};
  int err = 0;
  uhs_push_root(rt, &root, &text);
  for (;;) {
    text = uhs_eval(rt, text);
    int done = uhs_info_at((W *)text)->tag == 3;
    if (!done) {
      uint32_t c = uhs_expect_char(rt, ((W *)text)[1]);
      if (stream->binary) {
        if (c > 255) { err = EILSEQ; break; }
        uhs_buf_char(&buf,(char)c);
      } else uhs_buf_utf8(&buf,c);
      text = ((W *)text)[2];
    }
    if (done || buf.size >= 8192) {
      if (!stream->file) { err = EBADF; break; }
      if (buf.size && fwrite(buf.data,1,buf.size,stream->file) != buf.size) {
        err = errno ? errno : EIO;
        break;
      }
      buf.size = 0;
    }
    if (done) break;
  }
  free(buf.data);
  uhs_pop_root(rt, &root);
  return err;
}

static void uhs_host_write(UhsRT *rt, FILE *file, W text) {
  UhsStream stream = {NULL,file,0,1,0,0,0};
  if (!file) uhs_die("cannot open output file");
  if (uhs_write_text(rt,&stream,text)) uhs_die("output write failed");
}

static W uhs_adopt_stream(UhsRT *rt, FILE *file, int64_t mode, int binary) {
  /* Do the moving allocation before linking the new unmarked stream. */
  W *node = (W *)uhs_alloc(rt,2);
  UhsStream *s = (UhsStream *)malloc(sizeof *s);
  if (!s) { fclose(file); uhs_die("out of memory (file handle)"); }
  *s = (UhsStream){uhs_streams,file,mode == 0 || mode == 3,mode != 0,binary,0,0};
  uhs_streams = s;
  node[0] = (W)&uhs_info_handle;
  node[1] = (W)s;
  return (W)node;
}

static W uhs_open_stream(UhsRT *rt, W path, int64_t mode, int binary) {
  static const char *const modes[] = {"r","w","a","r+","rb","wb","ab","r+b"};
  UhsBuf name = {0,0,0};
  if (mode < 0 || mode > 3) return uhs_io_failure(rt,IO_OTHER,"invalid open mode");
  uhs_b_string_bytes(rt,path,&name,0);
  if (!name.size || strlen(name.data) != name.size) {
    free(name.data);
    return uhs_io_failure(rt,IO_OTHER,"invalid file name");
  }
  FILE *file = fopen(name.data,modes[mode + (binary ? 4 : 0)]);
  if (!file && mode == 3 && errno == ENOENT) file = fopen(name.data,binary ? "w+b" : "w+");
  int err = errno;
  free(name.data);
  if (!file) return uhs_file_failure(rt,err);
  return uhs_adopt_stream(rt,file,mode,binary);
}

static int uhs_close_stream(UhsStream *s) {
  FILE *file = s->file;
  s->file = NULL;
  if (!file) return 0;
  if (file == stdin) return 0;
  if (file == stdout || file == stderr) return fflush(file);
  return fclose(file);
}

/* Every unevaluated tail keeps the handle alive. Stop at a newline on
   interactive input rather than waiting for a full chunk. */
static W uhs_lazy_input(UhsRT *rt, W handle) {
  UhsStream *s = (UhsStream *)((W *)handle)[1];
  if (!s->file) uhs_die("hGetContents: delayed read on closed handle");
  uint32_t chars[1024];
  size_t count = 0;
  while (count < sizeof(chars)/sizeof(chars[0])) {
    int64_t c = s->binary ? fgetc(s->file) : uhs_decode_scalar(s->file);
    if (c < 0) {
      int failed = c < -1 || ferror(s->file);
      if (uhs_close_stream(s) || failed) uhs_die("hGetContents: read failed");
      break;
    }
    chars[count++] = (uint32_t)c;
    if (s->file == stdin && c == '\n') break;
  }
  W tail = s->file ? uhs_make_node(rt,&uhs_read_chunk,1,handle,0,0) : UHS_NIL;
  return uhs_prepend_units(rt,chars,count,UHS_SCALARS,tail);
}

static W uhs_stream_input(UhsRT *rt, W handle, UhsStream *s, int op) {
  if (!s->read) return uhs_io_failure(rt,IO_OTHER,"handle is not readable");
  if (op == L_HGETCONTENTS) {
    s->deferred = 1;
    return uhs_make_node(rt,&uhs_read_chunk,1,handle,0,0);
  }
  if (op == L_EOF) {
    int c = fgetc(s->file);
    if (c == EOF) return ferror(s->file) ? uhs_file_failure(rt,errno) : UHS_TRUE;
    if (ungetc(c,s->file) == EOF) return uhs_file_failure(rt,errno);
    return UHS_FALSE;
  }
  size_t n = 0, capacity = 0;
  uint32_t *chars = NULL;
  for (;;) {
    int64_t c = s->binary ? fgetc(s->file) : uhs_decode_scalar(s->file);
    if (c < 0) {
      if (c < -1 || ferror(s->file)) {
        int err = c == -2 ? EILSEQ : errno;
        free(chars);
        return uhs_file_failure(rt,err);
      }
      if (!n && op != L_STRICT_CONTENTS) return uhs_io_failure(rt,IO_EOF,"end of file");
      break;
    }
    if (op == L_HGET) return UHS_MKCHAR(c);
    if (op == L_HGETLINE && c == '\n') break;
    if (n == capacity) {
      if (capacity >= SIZE_MAX / sizeof(*chars) / 2) uhs_die("input too large");
      capacity = capacity ? 2 * capacity : 256;
      chars = (uint32_t *)realloc(chars,capacity*sizeof(*chars));
      if (!chars) uhs_die("out of memory (handle input)");
    }
    chars[n++] = (uint32_t)c;
  }
  /* Materialize the contents before leaving withFile's dynamic scope. */
  if (op == L_STRICT_CONTENTS && uhs_close_stream(s)) {
    int err = errno;
    free(chars);
    return uhs_file_failure(rt,err);
  }
  W result = uhs_mk_chars(rt,chars,n);
  free(chars);
  return result;
}

/* ---------------- bounds-checked native storage and scalar IO ------------ */

static W uhs_buffer_node(UhsRT *rt, int64_t length, int sentinel, size_t words) {
  if (length < 0 || (uint64_t)length >= SIZE_MAX - sizeof(UhsBlock))
    uhs_die("invalid allocation size");
  W *node = (W *)uhs_alloc(rt,words);
  size_t size = (size_t)length + sentinel;
  UhsBlock *block = (UhsBlock *)calloc(1,sizeof(UhsBlock) + size);
  if (!block) uhs_die("out of foreign memory");
  block->size = size;
  block->next = uhs_blocks;
  uhs_blocks = block;
  node[0] = (W)&uhs_info_buffer;
  node[1] = (W)block;
  node[2] = 0;
  return (W)node;
}

static W uhs_buffer(UhsRT *rt, int64_t length, int sentinel) {
  return uhs_buffer_node(rt,length,sentinel,3);
}

/* Text uses the same traced byte storage as Ptr, with a different info
   table. Its second payload word is a scalar count, never a byte offset. */
static W uhs_new_packed(UhsRT *rt, size_t bytes, size_t count, int raw) {
  if (bytes > INT64_MAX) uhs_die("Text too large");
  W *node = (W *)uhs_buffer_node(rt,(int64_t)bytes,0,5);
  node[0] = (W)(raw ? &uhs_info_bytes : &uhs_info_text);
  node[2] = count;
  node[3] = 0;
  node[4] = bytes;
  return (W)node;
}

static size_t uhs_offset(W value, int64_t delta, size_t bytes) {
  if (!value || UHS_ISIMM(value) || uhs_info_at((W *)value) != &uhs_info_buffer)
    uhs_die("expected Ptr");
  UhsBlock *block = (UhsBlock *)((W *)value)[1];
  size_t old = ((W *)value)[2];
  if (delta < 0 ? UINT64_C(0) - (uint64_t)delta > old : (uint64_t)delta > block->size - old)
    uhs_die("pointer offset out of bounds");
  size_t off = old + (size_t)delta;
  if (bytes > block->size - off) uhs_die("foreign buffer access out of bounds");
  return off;
}

static unsigned char *uhs_address(W value, int64_t index, size_t width) {
  if (!width || index > INT64_MAX/(int64_t)width || index < INT64_MIN/(int64_t)width)
    uhs_die("invalid element offset");
  size_t pos = uhs_offset(value,index*(int64_t)width,width);
  return ((UhsBlock *)((W *)value)[1])->data + pos;
}

/* C calls may borrow the address during the call, but never expose raw C
   pointers to the moving collector. Snapshot C-owned results immediately. */
W uhs_copy_cstring(UhsRT *rt, const char *text) {
  if (!text) uhs_die("ccall returned null CString");
  size_t length = strlen(text);
  if (length > INT64_MAX) uhs_die("CString too large");
  W value = uhs_buffer(rt,(int64_t)length,1);
  memcpy(uhs_address(value,0,1),text,length);
  return value;
}

const char *uhs_cstring_data(W value) {
  size_t offset = uhs_offset(value,0,1);
  UhsBlock *block = (UhsBlock *)((W *)value)[1];
  if (!memchr(block->data+offset,0,block->size-offset)) uhs_die("unterminated CString");
  return (const char *)(block->data+offset);
}

static W uhs_native_io(UhsRT *rt, int op, W *a, W *b, W *c) {
  if (op == L_NEW_CALLBACK) {
    if (uhs_callback_id == INT_MAX) return uhs_io_failure(rt,IO_OTHER,"callback handle limit");
    UhsCallback *c = malloc(sizeof *c);
    if (!c) uhs_die("out of memory (callback)");
    *c = (UhsCallback){uhs_callbacks,rt,++uhs_callback_id,*a};
    uhs_callbacks = c;
    return uhs_mk_int(rt,c->id);
  }
  if (op == L_FREE_CALLBACK) {
    int64_t key = uhs_expect_int(rt,*a);
    UhsCallback **link = &uhs_callbacks;
    while (*link && ((*link)->rt != rt || (*link)->id != key)) link = &(*link)->next;
    if (!*link) return uhs_io_failure(rt,IO_OTHER,"unknown callback handle");
    UhsCallback *c = *link;
    *link = c->next;
    free(c);
    return UHS_UNIT;
  }
  if (op == L_NEW_CSTRING) {
    UhsBuf text = {0,0,0};
    uhs_b_string_bytes(rt,*a,&text,0);
    W value = uhs_copy_cstring(rt,text.data ? text.data : "");
    free(text.data);
    return value;
  }
  if (op == L_PEEK_CSTRING) {
    *a = uhs_eval(rt,*a);
    const char *text = uhs_cstring_data(*a);
    return uhs_utf8_list(rt,(const unsigned char *)text,strlen(text));
  }
  if (op == L_BREAD) {
    UhsBuf buf = {0};
    uhs_b_string_bytes(rt,*a,&buf,0);
    if (!buf.size || strlen(buf.data) != buf.size) { free(buf.data); return uhs_file_failure(rt,EINVAL); }
    FILE *file = fopen(buf.data,"rb");
    int err = errno;
    free(buf.data);
    if (!file) return uhs_file_failure(rt,err);
    buf = (UhsBuf){0};
    while (!feof(file) && !ferror(file)) {
      uhs_buf_need(&buf,16384);
      buf.size += fread(buf.data+buf.size,1,16384,file);
    }
    err = ferror(file) ? (errno ? errno : EIO) : 0;
    if (fclose(file) && !err) err = errno;
    if (err) { free(buf.data); return uhs_file_failure(rt,err); }
    W bytes = uhs_new_packed(rt,buf.size,buf.size,1);
    if (buf.size) memcpy(uhs_text_data(bytes)->data,buf.data,buf.size);
    free(buf.data);
    return bytes;
  }
  if (op == L_FULL_CELL) {
    W cell = uhs_make_node(rt,&uhs_info_queue,2,*a,0,0);
    return uhs_make_node(rt,&uhs_info_queue,2,cell,cell,0);
  }
  if (op == L_EXIT_CODE) exit((int)uhs_expect_int(rt,*a));
#ifdef UHS_WITH_PLATFORM
  if (op >= L_SYSTEM && op <= L_LIST_DIR) return uhs_platform_io(rt,op,a,b,c);
#endif
  if (op == L_EVALUATE) return uhs_eval(rt,*a);
  if (op == L_THROW_IO || op == L_THROW_ANY) {
    *a = uhs_eval(rt,*a);
    if (UHS_ISIMM(*a) || (uhs_info_at((W *)*a) != &uhs_info_exception &&
        (op != L_THROW_ANY || uhs_info_at((W *)*a) != &uhs_info_typed))) uhs_die("expected exception");
    return uhs_raise(rt,*a);
  }
  if (op == L_OPEN || op == L_OPEN_BINARY) {
    int64_t mode = uhs_expect_int(rt,*b);
    return uhs_open_stream(rt,*a,mode,op == L_OPEN_BINARY);
  }
  if (op == L_NEW_REF) return uhs_make_node(rt,&uhs_info_ref,1,*a,0,0);
  if (op >= L_READ_REF && op <= L_ATOMIC_REF) {
    *a = uhs_eval(rt,*a);
    if (UHS_ISIMM(*a) || uhs_info_at((W *)*a) != &uhs_info_ref) uhs_die("expected IORef");
    W old = ((W *)*a)[1];
    if (op == L_READ_REF) return old;
    if (op == L_SWAP_REF) { ((W *)*a)[1] = *b; return old; }
    if (op == L_ATOMIC_REF) {
      /* A scheduler step is atomic. Keep the pair in the caller's rooted
         scratch slot while forcing each component independently. */
      *c = uhs_eval(rt,uhs_apply(rt,*b,old));
      if (UHS_ISIMM(*c) || uhs_info_at((W *)*c)->size != 2) uhs_die("atomicModifyIORef': expected pair");
      ((W *)*a)[1] = ((W *)*c)[1];
      *b = uhs_eval(rt,((W *)*c)[1]);
      return uhs_eval(rt,((W *)*c)[2]);
    }
    if (op == L_MOD_REF) *b = uhs_make_node(rt,&uhs_info_h_apply,2,*b,old,0);
    if (op == L_STRICT_REF) *b = uhs_eval(rt,uhs_apply(rt,*b,old));
    ((W *)*a)[1] = *b;
    return UHS_UNIT;
  }
  if (op == L_MALLOC || op == L_MALLOC0)
    return uhs_buffer(rt,uhs_expect_int(rt,*a),op == L_MALLOC0);
  if (op == L_READ_INT || op == L_PRINTF) {
    UhsBuf buf = {0,0,0};
    uhs_b_string_bytes(rt,*a,&buf,0);
    if (!buf.size || strlen(buf.data) != buf.size) uhs_die("invalid numeric text");
    if (op == L_READ_INT) {
      char *end;
      errno = 0;
      long long n = strtoll(buf.data,&end,10);
      if (errno || *end || end == buf.data) {
        free(buf.data);
        return uhs_io_failure(rt,IO_USER,"readIO: expected Int");
      }
      free(buf.data);
      return uhs_mk_int(rt,(int64_t)n);
    }
    double value = uhs_expect_double(rt,*b);
    /* Interpret a restricted format rather than passing user text to libc. */
    int consumed = 0;
    for (size_t i = 0; i < buf.size; i++) {
      if (buf.data[i] != '%') { putchar(buf.data[i]); continue; }
      if (buf.data[++i] == '%') { putchar('%'); continue; }
      int precision = 6;
      if (buf.data[i] == '.') {
        ++i; precision = 0;
        while (buf.data[i] >= '0' && buf.data[i] <= '9') {
          precision = 10*precision + buf.data[i++] - '0';
          if (precision > 1000) uhs_die("printf: precision too large");
        }
      }
      if (buf.data[i] != 'f' || consumed++) uhs_die("printf: expected one floating point conversion");
      printf("%.*f",precision,value);
    }
    free(buf.data);
    return UHS_UNIT;
  }
  if (op >= L_CLOSE && op <= L_PUT_BUF) {
    *a = uhs_eval(rt,*a);
    if (UHS_ISIMM(*a) || uhs_info_at((W *)*a) != &uhs_info_handle) uhs_die("expected Handle");
    UhsStream *s = (UhsStream *)((W *)*a)[1];
    if (op == L_CLOSE) return uhs_close_stream(s) ? uhs_file_failure(rt,errno) : UHS_UNIT;
    if (op == L_CLOSED) return uhs_bool(!s->file);
    if (op == L_IS_OPEN) return uhs_bool(s->file && !s->deferred);
    if (!s->file || s->deferred) return uhs_io_failure(rt,IO_OTHER,"handle is closed");
    if (op >= L_EOF && op <= L_STRICT_CONTENTS) return uhs_stream_input(rt,*a,s,op);
    if (op == L_GET_BUF) {
      if (!s->read) return uhs_io_failure(rt,IO_OTHER,"handle is not readable");
    } else if (!s->write) return uhs_io_failure(rt,IO_OTHER,"handle is not writable");
    if (op == L_FLUSH) return fflush(s->file) ? uhs_file_failure(rt,errno) : UHS_UNIT;
    if (op == L_HPUT || op == L_HPUTLN) {
      int err = uhs_write_text(rt,s,*b);
      if (err) return uhs_file_failure(rt,err);
      if (op == L_HPUTLN && fputc('\n',s->file) == EOF) return uhs_file_failure(rt,errno);
      return UHS_UNIT;
    }
    *b = uhs_eval(rt,*b);
    int64_t n = op == L_PUT_BYTES ? (int64_t)uhs_view_len(*b) : uhs_expect_int(rt,*c);
    if (!s->file) return uhs_io_failure(rt,IO_OTHER,"handle is closed");
    if (n < 0 || (uint64_t)n > SIZE_MAX) return uhs_io_failure(rt,IO_OTHER,"invalid buffer length");
    size_t off = op == L_PUT_BYTES ? ((W *)*b)[3] : uhs_offset(*b,0,(size_t)n);
    UhsBlock *block = (UhsBlock *)((W *)*b)[1];
    FILE *file = s->file;
#ifdef _WIN32
    if (op != L_GET_BUF && !s->binary) fflush(file);
    int mode = s->binary ? -1 : _setmode(_fileno(file),_O_BINARY);
#endif
    size_t done = op == L_GET_BUF ? fread(block->data + off,1,(size_t)n,file)
                                  : fwrite(block->data + off,1,(size_t)n,file);
    int failed = ferror(file) || (op != L_GET_BUF && done != (size_t)n);
    int err = errno;
#ifdef _WIN32
    if (mode != -1) {
      if (op != L_GET_BUF && fflush(file)) { failed = 1; err = errno; }
      _setmode(_fileno(file),mode);
    }
#endif
    if (failed) return uhs_file_failure(rt,err);
    return op == L_GET_BUF ? uhs_mk_int(rt,(int64_t)done) : UHS_UNIT;
  }
  *a = uhs_eval(rt,*a);
  int64_t i = op >= L_GET_D ? uhs_expect_int(rt,*b) : 0;
  W *value = op >= L_GET_D ? c : b;
  if (op == L_PEEK_D || op == L_GET_D) {
    double d;
    memcpy(&d,uhs_address(*a,i,sizeof d),sizeof d);
    return uhs_mk_double(rt,d);
  }
  if (op == L_PEEK_B || op == L_GET_B) return UHS_MKINT(*uhs_address(*a,i,1));
  if (op == L_POKE_D || op == L_SET_D) {
    double d = uhs_expect_double(rt,*value);
    memcpy(uhs_address(*a,i,sizeof d),&d,sizeof d);
  } else {
    int64_t byte = uhs_expect_int(rt,*value);
    *uhs_address(*a,i,1) = (unsigned char)byte;
  }
  return UHS_UNIT;
}

/* ---------------- builtin dispatch and registry ---------------- */

static int32_t uhs_char_delta(int32_t c, const int32_t (*table)[4], size_t hi) {
  size_t lo = 0;
  while (lo < hi) {
    size_t mid = lo + (hi-lo)/2;
    const int32_t *r = table[mid];
    if (c < r[0]) hi = mid;
    else if (c > r[1]) lo = mid+1;
    else return (c-r[0]) % r[2] == 0 ? r[3] : 0;
  }
  return 0;
}

#define UHS_CHAR_DELTA(c,t) uhs_char_delta((c),(t),sizeof(t)/sizeof((t)[0]))

static W uhs_runtime_invoke(UhsRT *rt, int label, W node, int argc, W *argv) {
  W a = argc > 0 ? argv[0] : 0;
  W b = argc > 1 ? argv[1] : 0;
  W c = argc > 2 ? argv[2] : 0;
  W result = 0;
  UhsRoot rn, ra, rb, rc;
  uhs_push_root(rt, &rn, &node);
  uhs_push_root(rt, &ra, &a);
  uhs_push_root(rt, &rb, &b);
  uhs_push_root(rt, &rc, &c);

  if (label >= L_READ_INT && label < L_ACTION_END) {
    UhsInfo *info = &uhs_actions[label-L_READ_INT];
    result = uhs_make_node(rt,info,info->size,a,b,c);
  } else if (label >= L_READ_INT+L_DELAY && label <= L_PUT_BUF+L_DELAY) {
    UhsInfo *info = uhs_info_at((W *)node);
    a = ((W *)node)[1];
    if (info->size > 1) b = ((W *)node)[2];
    if (info->size > 2) c = ((W *)node)[3];
    result = uhs_native_io(rt,label-L_DELAY,&a,&b,&c);
  } else switch (label) {
    case L_BINDEX: {
      a = uhs_eval(rt,a);
      int64_t i = uhs_expect_int(rt,b);
      if (i < 0 || (uint64_t)i >= uhs_view_len(a)) uhs_die("ByteString index out of range");
      result = UHS_MKINT(uhs_view_data(a)[i]);
      break;
    }
    case L_BTAKE: case L_BDROP: {
      int64_t n = uhs_expect_int(rt,a);
      b = uhs_eval(rt,b);
      size_t size = uhs_view_len(b);
      size_t cut = n < 0 ? 0 : (uint64_t)n > size ? size : (size_t)n;
      size_t len = label == L_BTAKE ? cut : size-cut;
      if (len == size) result = b;
      else if (!len) result = (W)uhs_empty_bytes;
      else {
        result = uhs_alloc(rt,5);
        W *view = (W *)result;
        view[0] = (W)&uhs_info_bytes;
        view[1] = ((W *)b)[1];
        view[2] = view[4] = len;
        view[3] = ((W *)b)[3] + (label == L_BTAKE ? 0 : cut);
      }
      break;
    }
    case L_DECODE_UTF8: case L_ENCODE_UTF8: {
      /* Text is already UTF-8. Retain its traced immutable block, but
         switch the cached length from character count to byte count. */
      a = uhs_eval(rt,a);
      UhsBlock *block = uhs_text_data(a);
      size_t count = 0, len = uhs_view_len(a);
      if (label == L_DECODE_UTF8) uhs_utf8_decode(rt,uhs_view_data(a),len,&count);
      result = uhs_alloc(rt,5);
      ((W *)result)[0] = (W)(label == L_DECODE_UTF8 ? &uhs_info_text : &uhs_info_bytes);
      ((W *)result)[1] = (W)block;
      ((W *)result)[2] = label == L_DECODE_UTF8 ? count : len;
      ((W *)result)[3] = ((W *)a)[3];
      ((W *)result)[4] = len;
      break;
    }
    case L_BUNPACK: {
      a = uhs_eval(rt,a);
      result = uhs_prepend_units(rt,uhs_view_data(a),uhs_view_len(a),UHS_BYTES,UHS_NIL);
      break;
    }
    case L_TEMPTY: case L_BEMPTY: result = uhs_new_packed(rt,0,0,label == L_BEMPTY); break;
    case L_TPACK: case L_TCONCAT: case L_BPACK: case L_BCONCAT: {
      UhsBuf buf = {0,0,0};
      size_t count = 0;
      if (label == L_TPACK) {
        count = uhs_b_string_bytes(rt,a,&buf,UHS_PACK_TEXT);
      } else {
        for (;;) {
          a = uhs_eval(rt,a);
          if (UHS_ISIMM(a)) uhs_die("Text.concat: expected list");
          if (uhs_info_at((W *)a)->tag == 3) break;
          if (uhs_info_at((W *)a)->tag != 2) uhs_die("Text.concat: expected list");
          b = uhs_eval(rt,((W *)a)[1]);
          if (label == L_BPACK) {
            uhs_buf_char(&buf,(char)(unsigned char)uhs_expect_int(rt,b));
            ++count;
          } else {
            uhs_buf_data(&buf,(const char *)uhs_view_data(b),uhs_view_len(b));
            count += ((W *)b)[2];
          }
          a = ((W *)a)[2];
        }
      }
      result = uhs_new_packed(rt,buf.size,count,label == L_BPACK || label == L_BCONCAT);
      if (buf.size) memcpy(uhs_text_data(result)->data,buf.data,buf.size);
      free(buf.data);
      break;
    }
    case L_TAPPEND: case L_BAPPEND: {
      a = uhs_eval(rt,a);
      b = uhs_eval(rt,b);
      size_t left = uhs_view_len(a), right = uhs_view_len(b);
      if (!left) result = b;
      else if (!right) result = a;
      else {
        if (left > SIZE_MAX - right) uhs_die("Text too large");
        result = uhs_new_packed(rt,left+right,((W *)a)[2] + ((W *)b)[2],label == L_BAPPEND);
        unsigned char *data = uhs_text_data(result)->data;
        memcpy(data,uhs_view_data(a),left);
        memcpy(data+left,uhs_view_data(b),right);
      }
      break;
    }
    case L_TUNPACK:
      a = uhs_eval(rt,a);
      result = uhs_text_list(rt,a);
      break;
    case L_TLEN: case L_BLEN:
      a = uhs_eval(rt,a);
      (void)uhs_text_data(a);
      result = uhs_mk_int(rt,(int64_t)((W *)a)[2]);
      break;
    case L_H_READ_CHUNK: result = uhs_lazy_input(rt,((W *)node)[1]); break;
    case L_UNSAFE_IO: result = uhs_perform_io(rt,a); break;
    case L_THROW_PURE:
      a = uhs_eval(rt,a);
      uhs_unwind(rt,uhs_raise(rt,a));
      break;
    case L_PACK_EXCEPTION:
      result = uhs_make_node(rt,&uhs_info_typed,3,a,b,c);
      break;
    case L_CASE_EXCEPTION: {
      /* caseException key ex (success,miss). Only unpack a payload after
         checking its nominal key. The empty key denotes a native IOError. */
      a = uhs_eval(rt,a);
      b = uhs_eval(rt,b);
      c = uhs_eval(rt,c);
      int native = uhs_info_at((W *)b) == &uhs_info_exception;
      if (!native && uhs_info_at((W *)b) != &uhs_info_typed) uhs_die("expected SomeException");
      int matched = native ? uhs_info_at((W *)a)->tag == 3 : uhs_equal(rt,a,((W *)b)[1]);
      result = matched ? uhs_apply(rt,((W *)c)[1],native ? b : ((W *)b)[3]) : ((W *)c)[2];
      break;
    }
    case L_DISPLAY_EXCEPTION:
      a = uhs_eval(rt,a);
      if (uhs_info_at((W *)a) == &uhs_info_exception) result = uhs_b_show(rt,a);
      else {
        if (uhs_info_at((W *)a) != &uhs_info_typed) uhs_die("expected SomeException");
        b = uhs_eval(rt,((W *)a)[2]);
        result = ((W *)b)[2];
      }
      break;
    case L_USER_ERROR:
      result = uhs_make_node(rt,&uhs_info_exception,2,UHS_MKINT(IO_USER),a,0);
      break;
    case L_IO_MESSAGE: case L_IS_USER: case L_IS_MISSING: case L_IS_PERMISSION: case L_IS_EOF:
      a = uhs_eval(rt,a);
      if (UHS_ISIMM(a) || uhs_info_at((W *)a) != &uhs_info_exception) uhs_die("expected IOError");
      if (label == L_IO_MESSAGE) result = ((W *)a)[2];
      else result = uhs_bool(UHS_INTVAL(((W *)a)[1]) == IO_USER + label - L_IS_USER);
      break;
    case L_SHOW_AS: {
      UhsBuf shape = {0,0,0};
      uhs_b_string_bytes(rt,a,&shape,0);
      result = uhs_show_as(rt,b,shape.data,UHS_NIL);
      free(shape.data);
      break;
    }
    case L_SHOWS: result = uhs_show_as(rt,a,NULL,b); break;
    case L_ENCODE_D: case L_ENCODE_F: {
      a = uhs_eval(rt,a);
      int64_t e = uhs_expect_int(rt,b);
      UhsZ m = uhs_z_value(a);
      int64_t bits = (int64_t)uhs_mag_bits(m);
      double d;
      if (!bits || e < -1075-bits) d = m.neg ? -0.0 : 0.0;
      else if (e > 1024-bits) d = m.neg ? -INFINITY : INFINITY;
      else {
        UhsZ num = uhs_mag_shift(m,e > 0 ? (size_t)e : 0);
        UhsZ one = uhs_z_value(UHS_MKINT(1));
        UhsZ den = uhs_mag_shift(one,e < 0 ? (size_t)-e : 0);
        num.neg = m.neg;
        d = uhs_z_ratio(num,den,label == L_ENCODE_F);
        uhs_z_free(num); uhs_z_free(one); uhs_z_free(den);
      }
      uhs_z_free(m);
      result = label == L_ENCODE_F ? uhs_mk_float(rt,(float)d) : uhs_mk_double(rt,d);
      break;
    }
    case L_READ_D: case L_READ_F: {
      UhsBuf buf = {0};
      uhs_b_string_bytes(rt,a,&buf,0);
      if (!buf.size) uhs_die("empty decimal literal");
      char *end;
      double d = label == L_READ_F ? (double)strtof(buf.data,&end) : strtod(buf.data,&end);
      if (end != buf.data+buf.size) uhs_die("invalid decimal literal");
      free(buf.data);
      result = label == L_READ_F ? uhs_mk_float(rt,(float)d) : uhs_mk_double(rt,d);
      break;
    }
    case L_SCALAR_ABS:
      a = uhs_eval(rt,a);
      if (uhs_is_big(a)) result = uhs_integer_op(rt,L_ZABS,a,0);
      else if (uhs_is_int_value(a)) result = uhs_int_value(a) < 0 ? uhs_mk_int(rt,uhs_int_neg(uhs_int_value(a))) : a;
      else if (uhs_single(a)) result = uhs_mk_float(rt,(float)fabs(uhs_double_val(a)));
      else result = uhs_mk_double(rt,fabs(uhs_expect_double(rt,a)));
      break;
    case L_SIGNIFICAND: case L_EXPONENT: {
      double x = uhs_expect_double(rt,a);
      if (!isfinite(x)) uhs_die("toRational: nonfinite value");
      int e = 0;
      int64_t n = (int64_t)ldexp(frexp(x,&e),53);
      e = n ? e-53 : 0;
      while (n && n%2 == 0) { n /= 2; ++e; }
      result = uhs_mk_int(rt,label == L_EXPONENT ? e : n);
      break;
    }
    case L_ZADD: case L_ZSUB: case L_ZMUL: case L_ZPOW:
    case L_ZQUOT: case L_ZREM: case L_ZDIV: case L_ZMOD:
    case L_ZNEG: case L_ZABS: case L_ZNARROW: case L_RATIO_D: case L_RATIO_F:
      a = uhs_eval(rt,a);
      if (argc > 1) b = uhs_eval(rt,b);
      result = uhs_integer_op(rt,label,a,b);
      break;
    case L_NADD: case L_NSUB: case L_NMUL: case L_NPOW:
      a = uhs_eval(rt,a);
      b = uhs_eval(rt,b);
      if (uhs_is_big(a) || uhs_is_big(b)) {
        result = uhs_integer_op(rt,L_ZADD+label-L_NADD,a,b);
      } else if (uhs_is_int_value(a) && uhs_is_int_value(b)) {
        result = label == L_NPOW ? uhs_mk_int(rt,uhs_int_pow(uhs_int_value(a),uhs_int_value(b)))
                                 : uhs_int_binary(rt,L_ADD+label-L_NADD,a,b);
      } else {
        double x = uhs_expect_double(rt,a), y = uhs_expect_double(rt,b);
        double z = label == L_NADD ? x+y : label == L_NSUB ? x-y :
                   label == L_NMUL ? x*y : uhs_double_pow(x,y);
        result = uhs_single(a) || uhs_single(b) ? uhs_mk_float(rt,(float)z) : uhs_mk_double(rt,z);
      }
      break;
    case L_PI: result = uhs_mk_double(rt,3.14159265358979323846); break;
    case L_TRACE: uhs_host_write(rt,stderr,a); fputc('\n',stderr); result = b; break;
    case L_SQRT: result = uhs_mk_double(rt,sqrt(uhs_expect_double(rt,a))); break;
    case L_FROM_INT: result = uhs_mk_double(rt,(double)uhs_expect_int(rt,a)); break;
    case L_TO_FLOAT: result = uhs_mk_float(rt,(float)uhs_expect_int(rt,a)); break;
    case L_ROUND: {
      double n = nearbyint(uhs_expect_double(rt,a));
      if (!(n >= -0x1p63 && n < 0x1p63)) uhs_die("round: outside the Int range");
      result = uhs_mk_int(rt,(int64_t)n);
      break;
    }
    case L_XOR: {
      uint64_t x = (uint64_t)uhs_expect_int(rt,a);
      uint64_t y = (uint64_t)uhs_expect_int(rt,b);
      result = uhs_mk_int(rt,uhs_bits_to_i64(x^y));
      break;
    }
    case L_SYSTEM_INFO: {
#if defined(_WIN32)
      const char *os = "mingw32";
#elif defined(__APPLE__)
      const char *os = "darwin";
#elif defined(__linux__)
      const char *os = "linux";
#elif defined(__FreeBSD__)
      const char *os = "freebsd";
#else
      const char *os = "unknown";
#endif
#if defined(__x86_64__) || defined(_M_X64)
      const char *arch = "x86_64";
#elif defined(__i386__) || defined(_M_IX86)
      const char *arch = "i386";
#elif defined(__aarch64__) || defined(_M_ARM64)
      const char *arch = "aarch64";
#elif defined(__arm__)
      const char *arch = "arm";
#else
      const char *arch = "unknown";
#endif
      result = uhs_mk_string(rt,uhs_expect_int(rt,a) ? arch : os);
      break;
    }
    case L_SHIFTL: {
      uint64_t x = (uint64_t)uhs_expect_int(rt,a);
      int64_t n = uhs_expect_int(rt,b);
      if (n < 0) uhs_die("shiftL: negative count");
      result = uhs_mk_int(rt,n >= 64 ? 0 : uhs_bits_to_i64(x << n));
      break;
    }
    case L_PTR_CAST: result = a; break;
    case L_PTR_ADD: {
      a = uhs_eval(rt,a);
      int64_t delta = uhs_expect_int(rt,b);
      size_t off = uhs_offset(a,delta,0);
      result = uhs_alloc(rt,3);
      ((W *)result)[0] = (W)&uhs_info_buffer;
      ((W *)result)[1] = ((W *)a)[1];
      ((W *)result)[2] = off;
      break;
    }
    case L_SZDOUBLE: result = UHS_MKINT(sizeof(double)); break;
    case L_SZBYTE: result = UHS_MKINT(1); break;
    case L_NEW_CHAN: case L_NEW_CELL:
      result = uhs_make_node(rt,&uhs_info_queue,2,0,0,0); break;
    case L_ADD: case L_SUB: case L_MUL:
    case L_QUOT: case L_REM: case L_DIV: case L_MOD:
      a = uhs_eval(rt, a);
      b = uhs_eval(rt, b);
      result = uhs_int_binary(rt, label, a, b);
      break;
    case L_DDIV: {
      a = uhs_eval(rt,a);
      b = uhs_eval(rt,b);
      double x = uhs_expect_double(rt,a), y = uhs_expect_double(rt,b);
      result = uhs_single(a) || uhs_single(b) ? uhs_mk_float(rt,(float)x/(float)y) : uhs_mk_double(rt,x/y);
      break;
    }
    case L_DPOW: result = uhs_mk_double(rt, uhs_double_pow(uhs_expect_double(rt, a), uhs_expect_double(rt, b))); break;
    case L_IPOW: result = uhs_mk_int(rt, uhs_int_pow(uhs_expect_int(rt, a), uhs_expect_int(rt, b))); break;
    case L_EQ: result = uhs_bool(uhs_equal(rt, a, b)); break;
    case L_NE: result = uhs_bool(!uhs_equal(rt, a, b)); break;
    case L_LT: result = uhs_bool(uhs_compare(rt, a, b) < 0); break;
    case L_LE: {
      int order = uhs_compare(rt, a, b);
      result = uhs_bool(order != 2 && order <= 0);
      break;
    }
    case L_GT: result = uhs_bool(uhs_compare(rt, a, b) == 1); break;
    case L_GE: {
      int order = uhs_compare(rt, a, b);
      result = uhs_bool(order != 2 && order >= 0);
      break;
    }
    case L_MIN: result = uhs_compare(rt, a, b) <= 0 ? a : b; break;
    case L_MAX: result = uhs_compare(rt, a, b) <= 0 ? b : a; break;
    case L_AND: result = uhs_expect_bool(rt, a) ? uhs_bool(uhs_expect_bool(rt, b)) : UHS_FALSE; break;
    case L_OR: result = uhs_expect_bool(rt, a) ? UHS_TRUE : uhs_bool(uhs_expect_bool(rt, b)); break;
    case L_NOT: result = uhs_bool(!uhs_expect_bool(rt, a)); break;
    case L_NEGATE:
      a = uhs_eval(rt, a);
      if (uhs_is_big(a)) result = uhs_integer_op(rt,L_ZNEG,a,0);
      else if (uhs_is_int_value(a)) result = uhs_mk_int(rt, uhs_int_neg(uhs_int_value(a)));
      else if (uhs_single(a)) result = uhs_mk_float(rt,-(float)uhs_double_val(a));
      else if (a != 0 && UHS_ISPTR(a) && uhs_info_at((W *)a)->tag == TAG_DOUBLE)
        result = uhs_mk_double(rt, -uhs_double_val(a));
      else uhs_die("negate: expected Int or Double");
      break;
    case L_ID: result = a; break;
    case L_CONST: result = a; break;
    case L_FLIP: {
      W partial = uhs_apply(rt, a, c);
      UhsRoot rp;
      uhs_push_root(rt, &rp, &partial);
      result = uhs_apply(rt, partial, b);
      uhs_pop_root(rt, &rp);
      break;
    }
    case L_COMPOSE: {
      W inner = uhs_make_node(rt, &uhs_info_h_apply, 2, b, c, 0);
      UhsRoot ri;
      uhs_push_root(rt, &ri, &inner);
      result = uhs_apply(rt, a, inner);
      uhs_pop_root(rt, &ri);
      break;
    }
    case L_APPLY: result = uhs_apply(rt, a, b); break;
    case L_SEQ: (void)uhs_eval(rt, a); result = b; break;
    case L_APPEND: result = uhs_b_append(rt, a, b); break;
    case L_INDEX: {
      int64_t index = uhs_expect_int(rt, b);
      UhsRoot rx;
      if (index < 0) uhs_die("!!: negative index");
      uhs_push_root(rt, &rx, &a);
      for (;;) {
        UhsInfo *info;
        a = uhs_eval(rt, a);
        if (a == 0 || UHS_ISIMM(a)) uhs_die("!!: expected list");
        info = uhs_info_at((W *)a);
        if (info->tag == 3) uhs_die("!!: index too large");
        if (info->tag != 2) uhs_die("!!: expected list");
        if (index == 0) { result = ((W *)a)[1]; break; }
        index--;
        a = ((W *)a)[2];
      }
      uhs_pop_root(rt, &rx);
      break;
    }
    case L_HEAD:
    case L_TAIL:
      a = uhs_eval(rt, a);
      if (a == 0 || UHS_ISIMM(a) || (uhs_info_at((W *)a))->tag == 3)
        uhs_die(label == L_HEAD ? "head: empty list" : "tail: empty list");
      if ((uhs_info_at((W *)a))->tag != 2) uhs_die("head/tail: expected list");
      result = ((W *)a)[label == L_HEAD ? 1 : 2];
      break;
    case L_NULL:
      a = uhs_eval(rt, a);
      if (a == 0 || UHS_ISIMM(a)) uhs_die("null: expected list");
      if ((uhs_info_at((W *)a))->tag == 3) result = UHS_TRUE;
      else if ((uhs_info_at((W *)a))->tag == 2) result = UHS_FALSE;
      else uhs_die("null: expected list");
      break;
    case L_FOLD_FILTER: case L_FOLD_MAP: case L_FOLD_PACKED: case L_FILTER_PACKED:
      result = uhs_fold_input(rt,argv,label); break;
    case L_SUM_PACKED: case L_PRODUCT_PACKED: case L_COUNT_PACKED:
      result = uhs_reduce_packed(rt,label,&a,&b); break;
    case L_COUNT_IF: result = uhs_count(rt,a,0,b); break;
    case L_FLAT_COUNT: result = uhs_count(rt,a,b,c); break;
    case L_FLAT_LENGTH: result = uhs_count(rt,0,a,b); break;
    case L_LAST_TAKE: {
      int64_t limit = uhs_expect_int(rt,a);
      c = 0;
      while (limit > 0) {
        --limit;
        b = uhs_eval(rt,b);
        if (uhs_info_at((W *)b)->tag == 3) break;
        c = ((W *)b)[1];
        b = ((W *)b)[2];
      }
      if (!c) uhs_die("last: empty list");
      result = c;
      break;
    }
    case L_LENGTH: {
      int64_t length = 0;
      UhsRoot rx;
      uhs_push_root(rt, &rx, &a);
      for (;;) {
        UhsInfo *info;
        a = uhs_eval(rt, a);
        if (a == 0 || UHS_ISIMM(a)) uhs_die("length: expected list");
        info = uhs_info_at((W *)a);
        if (info->tag == 3) break;
        if (info->tag != 2) uhs_die("length: expected list");
        length = uhs_int_add(length, 1);
        a = ((W *)a)[2];
      }
      result = uhs_mk_int(rt, length);
      uhs_pop_root(rt, &rx);
      break;
    }
    case L_REVERSE: result = uhs_b_reverse(rt, a); break;
    case L_CONCAT: result = uhs_b_concat(rt, a); break;
    case L_MAP: result = uhs_b_map(rt, a, b); break;
    case L_FILTER: result = uhs_b_filter(rt, a, b); break;
    case L_CONCATMAP: result = uhs_b_concatmap(rt, a, b); break;
    case L_FOLDR: result = uhs_b_foldr(rt, a, b, c); break;
    case L_ANDLIST: result = uhs_b_andor(rt, a, 1); break;
    case L_ORLIST: result = uhs_b_andor(rt, a, 0); break;
    case L_FST:
    case L_SND:
      result = uhs_project(rt,a,label == L_FST ? "1" : "2");
      break;
    case L_SHOW: result = uhs_b_show(rt, a); break;
    case L_SHOWN_LENGTH: result = uhs_show_as(rt,a,NULL,0); break;
    case L_ERROR: {
      UhsBuf buf = { 0, 0, 0 };
      (void)uhs_b_string_bytes(rt, a, &buf, 0);
      fflush(stdout);
      fputs("uhs: runtime error: ", stderr);
      if (buf.size) fwrite(buf.data, 1, buf.size, stderr);
      fputc('\n', stderr);
      free(buf.data);
      exit(1);
    }
    case L_UNDEFINED: uhs_die("undefined"); break;
    case L_ORD: result = uhs_mk_int(rt, (int64_t)uhs_expect_char(rt, a)); break;
    case L_DOUBLE_FLOAT: result = uhs_mk_float(rt,(float)uhs_expect_double(rt,a)); break;
    case L_FLOAT_DOUBLE: result = uhs_mk_double(rt,uhs_expect_double(rt,a)); break;
    case L_IS_NAN: case L_IS_INFINITE: case L_IS_NEG_ZERO: {
      double x = uhs_expect_double(rt,a);
      result = uhs_bool(label == L_IS_NAN ? isnan(x) : label == L_IS_INFINITE ? isinf(x) : x == 0 && signbit(x));
      break;
    }
    case L_IS_ALPHA: case L_IS_ALPHA_NUM: case L_IS_UPPER: case L_IS_LOWER: {
      uint32_t ch = uhs_expect_char(rt,a);
      result = uhs_bool(UHS_CHAR_DELTA(ch,uhs_classes) & (1 << (label-L_IS_ALPHA)));
      break;
    }
    case L_IS_HEX: case L_DIGIT_INT: {
      uint32_t ch = uhs_expect_char(rt,a);
      int digit = ch >= '0' && ch <= '9' ? (int)ch-'0' : ch >= 'A' && ch <= 'F' ? (int)ch-'A'+10 :
                  ch >= 'a' && ch <= 'f' ? (int)ch-'a'+10 : -1;
      if (label == L_DIGIT_INT && digit < 0) uhs_die("digitToInt: expected hex digit");
      result = label == L_IS_HEX ? uhs_bool(digit >= 0) : UHS_MKINT(digit);
      break;
    }
    case L_INT_DIGIT: {
      int64_t i = uhs_expect_int(rt,a);
      if (i < 0 || i > 15) uhs_die("intToDigit: outside range 0..15");
      result = UHS_MKCHAR("0123456789abcdef"[i]);
      break;
    }
    case L_TO_LOWER: case L_TO_UPPER: case L_IS_SPACE: case L_IS_DIGIT: {
      int32_t ch = (int32_t)uhs_expect_char(rt,a);
      if (label == L_IS_SPACE) result = uhs_bool(UHS_CHAR_DELTA(ch,uhs_spaces));
      else if (label == L_IS_DIGIT) result = uhs_bool(ch >= '0' && ch <= '9');
      else result = UHS_MKCHAR(ch + (label == L_TO_LOWER ? UHS_CHAR_DELTA(ch,uhs_lower) : UHS_CHAR_DELTA(ch,uhs_upper)));
      break;
    }
    case L_CHR: {
      int64_t code = uhs_expect_int(rt, a);
      if (code < 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff))
        uhs_die("chr: invalid Unicode codepoint");
      result = UHS_MKCHAR((uint32_t)code);
      break;
    }
    case L_FROMENUM:
      a = uhs_eval(rt,a);
      if (uhs_is_int_value(a)) result = a;
      else if (UHS_ISIMM(a)) result = uhs_mk_int(rt,UHS_CHARVAL(a));
      else {
        UhsInfo *info = uhs_info_at((W *)a);
        if (info->tag > UHS_MAX_CON_TAG || info->size) uhs_die("fromEnum: expected a scalar");
        result = uhs_mk_int(rt,info->tag == 5 ? 1 : (int64_t)info->entry);
      }
      break;
    case L_TOENUM: {
      int64_t code = uhs_expect_int(rt, a);
      if (code < 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff))
        uhs_die("toEnum: invalid Unicode codepoint");
      result = UHS_MKCHAR((uint32_t)code);
      break;
    }
    case L_PRINT: result = uhs_make_node(rt, &uhs_info_io_print, 1, a, 0, 0); break;
    case L_PUTSTR: result = uhs_make_node(rt, &uhs_info_io_putstr, 1, a, 0, 0); break;
    case L_PUTSTRLN: result = uhs_make_node(rt, &uhs_info_io_putstrln, 1, a, 0, 0); break;
    case L_PUTCHAR: result = uhs_make_node(rt, &uhs_info_io_putchar, 1, a, 0, 0); break;
    case L_GETLINE: result = uhs_io_getline(rt); break;
    case L_HOST_ARGS: {
      UhsRoot args_root;
      result = UHS_NIL;
      uhs_push_root(rt, &args_root, &result);
      for (int i = uhs_argc_() - 1; i > 0; --i) {
        W arg = uhs_mk_string(rt, uhs_argv_(i));
        result = uhs_mk_cons(rt, arg, result);
      }
      uhs_pop_root(rt, &args_root);
      break;
    }
    case L_HOST_EXIT: uhs_exit(1); break;
    case L_HOST_ENV: result = uhs_make_node(rt, &uhs_info_io_env, 1, a, 0, 0); break;
    case L_HOST_READ: result = uhs_make_node(rt, &uhs_info_io_read, 1, a, 0, 0); break;
    case L_HOST_EXISTS: result = uhs_make_node(rt, &uhs_info_io_exists, 1, a, 0, 0); break;
    case L_HOST_WRITE: result = uhs_make_node(rt, &uhs_info_io_write, 2, a, b, 0); break;
    case L_HOST_ERROR: result = uhs_make_node(rt, &uhs_info_io_error, 1, a, 0, 0); break;
    case L_HOST_COMMAND: result = uhs_make_node(rt, &uhs_info_io_command, 1, a, 0, 0); break;
    case L_IO_ERROR:
      uhs_host_write(rt, stderr, ((W *)node)[1]);
      result = UHS_UNIT;
      break;
    case L_IO_ENV:
    case L_IO_READ:
    case L_IO_EXISTS:
    case L_IO_WRITE:
    case L_IO_COMMAND: {
      UhsBuf buf = {0,0,0};
      uhs_b_string_bytes(rt, ((W *)node)[1], &buf, 0);
      if (!buf.size || strlen(buf.data) != buf.size) uhs_die("invalid host argument");
      if (label == L_IO_ENV) {
        const char *s = getenv(buf.data);
        result = uhs_mk_string(rt, s ? s : "");
      } else if (label == L_IO_EXISTS) {
        FILE *file = fopen(buf.data, "rb");
        result = uhs_bool(file != NULL);
        if (file) fclose(file);
      } else if (label == L_IO_READ) result = uhs_host_read(rt, buf.data);
      else if (label == L_IO_COMMAND) result = uhs_bool(system(buf.data) == 0);
      else {
        FILE *file = fopen(buf.data, "wb");
        uhs_host_write(rt, file, ((W *)node)[2]);
        if (fclose(file)) uhs_die("output close failed");
        result = UHS_UNIT;
      }
      free(buf.data);
      break;
    }
    case L_GETCHAR: {
      int64_t ch = uhs_read_char();
      if (ch < 0) uhs_die("getChar: end of file");
      result = UHS_MKCHAR(ch);
      break;
    }
    case L_RETURN: result = uhs_make_node(rt, &uhs_info_io_return, 1, a, 0, 0); break;
    case L_BIND: result = uhs_make_node(rt, &uhs_info_io_bind, 2, a, b, 0); break;
    case L_THEN: result = uhs_make_node(rt, &uhs_info_io_then, 2, a, b, 0); break;
    case L_FMAP: result = uhs_make_node(rt, &uhs_info_io_fmap, 2, a, b, 0); break;
    case L_SUM_MAP_RANGE: {
      int kind;
      int64_t i, hi, sum = 0;
      b = uhs_eval(rt, b);
      c = uhs_eval(rt, c);
      kind = uhs_enum_kind(b);
      if (!kind || kind != uhs_enum_kind(c)) uhs_die("range: expected matching Int or Char arguments");
      i = uhs_enum_code(b);
      hi = uhs_enum_code(c);
      while (i <= hi) {
        W x = kind == 1 ? uhs_mk_int(rt, i) : UHS_MKCHAR(i);
        sum = uhs_int_add(sum, uhs_expect_int(rt, uhs_apply(rt, a, x)));
        if (i == hi) break;
        ++i;
      }
      result = uhs_mk_int(rt, sum);
      break;
    }
    case L_RANGE_LENGTH:
    case L_SUM_RANGE: {
      int64_t lo, hi;
      uint64_t n, value;
      a = uhs_eval(rt, a);
      b = uhs_eval(rt, b);
      if (!uhs_enum_kind(a) || uhs_enum_kind(a) != uhs_enum_kind(b))
        uhs_die("range: expected matching Int or Char arguments");
      lo = uhs_enum_code(a);
      hi = uhs_enum_code(b);
      n = lo > hi ? 0 : (uint64_t)hi - (uint64_t)lo + 1;
      value = n;
      if (label == L_SUM_RANGE) value = uhs_sum_poly((uint64_t)lo,(uint64_t)hi,0,1,0);
      result = uhs_mk_int(rt, uhs_bits_to_i64(value));
      break;
    }
    case L_ENUMFROM:
    case L_ENUMFROMTO:
    case L_ENUMFROMTHEN:
    case L_ENUMFROMTHENTO:
    case L_H_ENUMFROM:
    case L_H_ENUMFROMTO:
    case L_H_ENUMFROMTHEN:
    case L_H_ENUMFROMTHENTO:
      if (label >= L_H_ENUMFROM && label <= L_H_ENUMFROMTHENTO) {
        a = ((W *)node)[1];
        if (label != L_H_ENUMFROM) b = ((W *)node)[2];
        if (label == L_H_ENUMFROMTHENTO) c = ((W *)node)[3];
      }
      result = uhs_b_enum(rt, label, a, b, c);
      break;

    case L_H_APPEND: result = uhs_b_append(rt, ((W *)node)[1], ((W *)node)[2]); break;
    case L_H_APPLY:
      rt->tail_fn = ((W *)node)[1];
      rt->tail_arg = ((W *)node)[2];
      rt->tail_call = 1;
      break;
    case L_H_APPLY2:
      a = ((W *)node)[1]; b = ((W *)node)[2]; c = ((W *)node)[3];
      if (uhs_info_at((W *)a)->tag == TAG_FUN && uhs_info_at((W *)a)->arity == 2) {
        rt->tail_fn = a;
        rt->ar[0] = b; rt->ar[1] = c;
        rt->tail_call = 2;
      } else {
        rt->tail_fn = uhs_apply(rt,a,b);
        rt->tail_arg = c;
        rt->tail_call = 1;
      }
      break;
    case L_H_MAP: result = uhs_b_map(rt, ((W *)node)[1], ((W *)node)[2]); break;
    case L_H_FILTER: result = uhs_b_filter(rt, ((W *)node)[1], ((W *)node)[2]); break;
    case L_H_CONCAT: result = uhs_b_concat(rt, ((W *)node)[1]); break;
    case L_H_CONCATMAP: result = uhs_b_concatmap(rt, ((W *)node)[1], ((W *)node)[2]); break;
    case L_H_FOLDR:
      result = uhs_b_foldr(rt, ((W *)node)[1], ((W *)node)[2], ((W *)node)[3]);
      break;

    case L_H_IO_PRINT: {
      W string = uhs_b_show(rt, ((W *)node)[1]);
      UhsRoot rs;
      uhs_push_root(rt, &rs, &string);
      uhs_output_string(rt, string);
      putchar('\n');
      result = UHS_UNIT;
      uhs_pop_root(rt, &rs);
      break;
    }
    case L_H_IO_PUTSTR:
    case L_H_IO_PUTSTRLN:
      uhs_output_string(rt, ((W *)node)[1]);
      if (label == L_H_IO_PUTSTRLN) putchar('\n');
      result = UHS_UNIT;
      break;
    case L_H_IO_PUTCHAR:
      uhs_print_char(uhs_expect_char(rt, ((W *)node)[1]));
      result = UHS_UNIT;
      break;
    case L_H_IO_RETURN: result = ((W *)node)[1]; break;
    case L_H_IO_BIND: {
      W value = uhs_perform_io(rt, ((W *)node)[1]);
      W action;
      UhsRoot rv, ra2;
      uhs_push_root(rt, &rv, &value);
      action = uhs_apply(rt, ((W *)node)[2], value);
      uhs_push_root(rt, &ra2, &action);
      result = uhs_perform_io(rt, action);
      uhs_pop_root(rt, &ra2);
      uhs_pop_root(rt, &rv);
      break;
    }
    case L_H_IO_THEN:
      (void)uhs_perform_io(rt, ((W *)node)[1]);
      result = uhs_perform_io(rt, ((W *)node)[2]);
      break;
    case L_H_IO_FMAP: {
      W value = uhs_perform_io(rt, ((W *)node)[2]);
      UhsRoot rv;
      uhs_push_root(rt, &rv, &value);
      result = uhs_make_node(rt, &uhs_info_h_apply, 2, ((W *)node)[1], value, 0);
      uhs_pop_root(rt, &rv);
      break;
    }
    default: uhs_die("unknown runtime entry label"); break;
  }

  uhs_pop_root(rt, &rc);
  uhs_pop_root(rt, &rb);
  uhs_pop_root(rt, &ra);
  uhs_pop_root(rt, &rn);
  return result;
}

/* Cooperative IO. Each task owns a rooted current action, continuation
   chain and temporary slots. A blocked read/write leaves the action intact
   for retry. Pure evaluation never changes task, even across moving GC. */
typedef struct UhsTask {
  UhsFrame roots;
  W slots[4];
  UhsTrap trap;
  size_t id;
  struct UhsTask *next;
} UhsTask;
static UhsInfo uhs_cont = {0,TAG_QUEUE,3,0,"io continuation"};

static UhsTask *uhs_task(UhsRT *rt, W action) {
  UhsTask *task = (UhsTask *)calloc(1,sizeof *task);
  if (!task) uhs_die("out of memory (IO task)");
  task->roots = (UhsFrame){rt->frames,task->slots,4};
  rt->frames = &task->roots;
  task->slots[0] = action;
  return task;
}

static int uhs_resume(UhsRT *rt, W *s);

static int uhs_step_body(UhsRT *rt, UhsTask *task, size_t *ids) {
  W *s = task->slots;
  s[0] = uhs_eval(rt,s[0]);
  if (UHS_ISIMM(s[0])) uhs_die("expected IO action");
  W *node = (W *)s[0];
  UhsInfo *info = uhs_info_at(node);
  int label = (int)info->entry;
  if (info->tag != TAG_FUN && info->tag != TAG_PAP) uhs_die("expected IO action");
  if (label == L_H_IO_BIND || label == L_H_IO_THEN || label == L_H_IO_FMAP ||
      label == L_CATCH_IO + L_DELAY || label == L_CATCH_ANY + L_DELAY) {
    int map = label == L_H_IO_FMAP;
    s[1] = uhs_make_node(rt,&uhs_cont,3,UHS_MKINT(label),node[map ? 1 : 2],s[1]);
    s[0] = ((W *)s[0])[map ? 2 : 1];
    return 1;
  }
  if (label == L_MY_THREAD) {
    s[3] = uhs_mk_int(rt,(int64_t)task->id);
  } else if (label == L_FORK+L_DELAY) {
    UhsTask *child = uhs_task(rt,node[1]);
    child->next = task->next;
    task->next = child;
    child->id = ++*ids;
    s[3] = uhs_mk_int(rt,(int64_t)*ids);
  } else if (label >= L_SEND+L_DELAY && label <= L_TRY_PUT+L_DELAY) {
    int op = label-L_DELAY;
    s[2] = uhs_eval(rt,node[1]);
    if (UHS_ISIMM(s[2]) || uhs_info_at((W *)s[2]) != &uhs_info_queue)
      uhs_die("expected Chan or MVar");
    W *q = (W *)s[2];
    if (op == L_TRY_PUT && q[1]) {
      s[3] = UHS_FALSE;
    } else if (op == L_PUT_CELL || op == L_TRY_PUT || op == L_SEND) {
      if (op == L_PUT_CELL && q[1]) return 0;
      W cell = uhs_make_node(rt,&uhs_info_queue,2,((W *)s[0])[2],0,0);
      q = (W *)s[2];
      if (q[2]) ((W *)q[2])[2] = cell;
      else q[1] = cell;
      q[2] = cell;
      s[3] = op == L_TRY_PUT ? UHS_TRUE : UHS_UNIT;
    } else {
      if (!q[1]) return 0;
      W *cell = (W *)q[1];
      s[3] = cell[1];
      if (op != L_READ_CELL) {
        q[1] = cell[2];
        if (!q[1]) q[2] = 0;
      }
    }
    s[2] = 0;
  } else {
    s[3] = uhs_apply(rt,s[0],UHS_MKINT(0));
  }
  return uhs_resume(rt,s);
}

static int uhs_resume(UhsRT *rt, W *s) {
  s[0] = 0;
  int raised = s[3] && UHS_ISPTR(s[3]) && uhs_info_at((W *)s[3]) == &uhs_info_failure;
  while (s[1]) {
    W *k = (W *)s[1];
    int code = (int)UHS_INTVAL(k[1]);
    s[2] = k[2];
    s[1] = k[3];
    if (code == L_CATCH_IO + L_DELAY || code == L_CATCH_ANY + L_DELAY) {
      if (!raised || (code == L_CATCH_IO + L_DELAY &&
          uhs_info_at((W *)((W *)s[3])[1]) != &uhs_info_exception)) {
        s[2] = 0;
        continue;
      }
      /* Pop the catch before invoking the handler: a rethrow goes to the
         next enclosing scope, not back to the same handler. */
      s[0] = uhs_apply(rt,s[2],((W *)s[3])[1]);
      s[2] = s[3] = 0;
      return 1;
    } else if (raised) {
      s[2] = 0;
    } else if (code == L_H_IO_FMAP) {
      s[3] = uhs_make_node(rt,&uhs_info_h_apply,2,s[2],s[3],0);
      s[2] = 0;
    } else {
      s[0] = code == L_H_IO_THEN ? s[2] : uhs_apply(rt,s[2],s[3]);
      s[2] = s[3] = 0;
      break;
    }
  }
  return raised ? -1 : 1;
}

static int uhs_step(UhsRT *rt, UhsTask *task, size_t *ids) {
  UhsTrap *outer = rt->trap;
  /* Put the mutable unwind chain on the task: modified automatic objects
     would become indeterminate across longjmp, including during a rethrow. */
  UhsTrap *trap = &task->trap;
  int status;
  trap->updates = NULL;
  trap->roots = rt->roots;
  trap->frames = rt->frames;
  trap->pending = rt->pending.count;
  trap->stack = (size_t)(rt->spBase - rt->sp);
  trap->arp = rt->arp;
  trap->failure = &task->slots[3];
  rt->trap = trap;
  if (setjmp(trap->jump) == 0) status = uhs_step_body(rt,task,ids);
  else status = uhs_resume(rt,task->slots);
  rt->trap = outer;
  return status;
}

static W uhs_schedule(UhsRT *rt, W action) {
  UhsFrame *saved = rt->frames;
  UhsTask *main_task = uhs_task(rt,action);
  size_t ids = 1;
  main_task->id = ids;
  while (main_task->slots[0]) {
    int progress = 0;
    for (UhsTask *t = main_task; t && main_task->slots[0]; t = t->next) {
      for (int turn = 0; turn < 256 && t->slots[0]; ++turn) {
        int status = uhs_step(rt,t,&ids);
        if (!status) break;
        if (status < 0) {
          W ex = ((W *)t->slots[3])[1];
          fflush(stdout);
          if (uhs_info_at((W *)ex) == &uhs_info_typed) {
            fputs("uhs: uncaught exception: ",stderr);
            W messages = uhs_eval(rt,((W *)ex)[2]);
            uhs_host_write(rt,stderr,((W *)messages)[2]);
          } else {
            fputs("uhs: uncaught IO error: ",stderr);
            uhs_host_write(rt,stderr,((W *)ex)[2]);
          }
          fputc('\n',stderr);
          if (t == main_task) exit(1);
        }
        progress = 1;
      }
      if (t != main_task && !t->slots[0]) t->slots[3] = 0;
    }
    if (!progress) uhs_die("deadlock: all IO tasks are blocked");
  }
  W result = main_task->slots[3];
  rt->frames = saved;
  while (main_task) {
    UhsTask *next = main_task->next;
    free(main_task);
    main_task = next;
  }
  return result;
}

/* abi_test predates direct eval/apply and has no generated dispatcher.  A
   weak fallback keeps that translation unit linkable; real generated programs
   provide the strong definition requested by the direct-C ABI.  Standalone
   single-file output defines UHS_NO_INVOKE_FALLBACK to avoid a redefinition. */
#ifndef UHS_NO_INVOKE_FALLBACK
#if defined(__GNUC__) || defined(__clang__)
__attribute__((weak))
#endif
W uhs_invoke(UhsRT *rt, int label, W node, int argc, W *argv) {
  if (label > 0 && label < 1000) return uhs_runtime_invoke(rt, label, node, argc, argv);
  (void)rt; (void)node; (void)argc; (void)argv;
  uhs_die("generated uhs_invoke is not linked");
  return 0;
}
#endif

#if defined(UHS_WITH_PLATFORM) && !defined(UHS_STANDALONE)
#include "platform.h"
#endif

typedef struct UhsBuiltinName {
  const char *name;
  W value;
} UhsBuiltinName;

static const UhsBuiltinName uhs_builtins[] = {
#define UHS_ACTION_NAME(n,l,a) { #n, (W)uhs_fun_##n },
  UHS_ACTIONS(UHS_ACTION_NAME)
  UHS_INTEGER_OPS(UHS_ACTION_NAME)
  { "myThreadId",(W)uhs_fun_myThreadId }, { "hostSystem",(W)uhs_fun_hostSystem }, { "xor",(W)uhs_fun_xorInt },
  { "toLower", (W)uhs_fun_toLower }, { "toUpper", (W)uhs_fun_toUpper },
  { "isSpace", (W)uhs_fun_isSpace }, { "isDigit", (W)uhs_fun_isDigit },
  { "isAlpha",(W)uhs_fun_isAlpha }, { "isAlphaNum",(W)uhs_fun_isAlphaNum },
  { "isUpper",(W)uhs_fun_isUpper }, { "intToDigit",(W)uhs_fun_intToDigit },
  { "isLower",(W)uhs_fun_isLower }, { "digitToInt",(W)uhs_fun_digitToInt }, { "isHexDigit",(W)uhs_fun_isHexDigit },
  { "double2Float",(W)uhs_fun_double2Float }, { "float2Double",(W)uhs_fun_float2Double },
  { "widenReal",(W)uhs_fun_float2Double },
  { "isNaN",(W)uhs_fun_isNaN }, { "isInfinite",(W)uhs_fun_isInfinite }, { "isNegativeZero",(W)uhs_fun_isNegativeZero },
  { "modifyIORef'", (W)uhs_fun_modifyIORefStrict },
  { "pi",(W)uhs_pi }, { "sqrt",(W)uhs_fun_sqrt }, { "fromIntegral",(W)uhs_fun_fromIntegral },
  { "shiftL",(W)uhs_fun_shiftL }, { "plusPtr",(W)uhs_fun_plusPtr }, { "castPtr",(W)uhs_fun_castPtr },
  { "sizeOfDouble",(W)uhs_fun_sizeDouble }, { "sizeOfByte",(W)uhs_fun_sizeByte },
  { "alignmentDouble",(W)uhs_fun_sizeDouble }, { "alignmentByte",(W)uhs_fun_sizeByte },
  { "newChan",(W)uhs_fun_newChan }, { "newEmptyMVar",(W)uhs_fun_newEmptyMVar },
  { "stdin",(W)uhs_standard[0] }, { "stdout",(W)uhs_standard[1] }, { "stderr",(W)uhs_standard[2] },
  { "trace",(W)uhs_fun_trace }, { "shows",(W)uhs_fun_shows },
  { "unsafePerformIO",(W)uhs_fun_unsafePerformIO }, { "userError",(W)uhs_fun_userError },
  { "packException",(W)uhs_fun_packException }, { "caseException",(W)uhs_fun_caseException },
  { "throwPure",(W)uhs_fun_throwPure },
  { "displayException",(W)uhs_fun_displayException },
  { "textPack",(W)uhs_fun_textPack }, { "textUnpack",(W)uhs_fun_textUnpack },
  { "textAppend",(W)uhs_fun_textAppend }, { "textConcat",(W)uhs_fun_textConcat },
  { "textLength",(W)uhs_fun_textLength }, { "textEmpty",(W)uhs_empty_text },
  { "encodeUtf8",(W)uhs_fun_encodeUtf8 }, { "bytesEmpty",(W)uhs_empty_bytes },
  { "decodeUtf8",(W)uhs_fun_decodeUtf8 }, { "bytesTake",(W)uhs_fun_bytesTake }, { "bytesDrop",(W)uhs_fun_bytesDrop },
  { "bytesIndex",(W)uhs_fun_bytesIndex },
  { "bytesPack",(W)uhs_fun_bytesPack }, { "bytesUnpack",(W)uhs_fun_bytesUnpack },
  { "bytesAppend",(W)uhs_fun_bytesAppend }, { "bytesConcat",(W)uhs_fun_bytesConcat },
  { "bytesLength",(W)uhs_fun_bytesLength },
  { "ioeGetErrorString",(W)uhs_fun_ioeGetErrorString }, { "isUserError",(W)uhs_fun_isUserError },
  { "isDoesNotExistError",(W)uhs_fun_isDoesNotExistError }, { "isPermissionError",(W)uhs_fun_isPermissionError },
  { "isEOFError",(W)uhs_fun_isEOFError },
  { "+", (W)uhs_fun_add }, { "-", (W)uhs_fun_sub }, { "*", (W)uhs_fun_mul },
  { "div", (W)uhs_fun_div }, { "mod", (W)uhs_fun_mod },
  { "quot", (W)uhs_fun_quot }, { "rem", (W)uhs_fun_rem },
  { "/", (W)uhs_fun_ddiv }, { "**", (W)uhs_fun_dpow }, { "^", (W)uhs_fun_ipow },
  { "==", (W)uhs_fun_eq }, { "/=", (W)uhs_fun_ne },
  { "<", (W)uhs_fun_lt }, { "<=", (W)uhs_fun_le },
  { ">", (W)uhs_fun_gt }, { ">=", (W)uhs_fun_ge },
  { "min", (W)uhs_fun_min }, { "max", (W)uhs_fun_max },
  { "&&", (W)uhs_fun_and }, { "||", (W)uhs_fun_or }, { "not", (W)uhs_fun_not },
  { "negate", (W)uhs_fun_negate }, { "id", (W)uhs_fun_id },
  { "const", (W)uhs_fun_const }, { "flip", (W)uhs_fun_flip },
  { ".", (W)uhs_fun_compose }, { "$", (W)uhs_fun_apply }, { "seq", (W)uhs_fun_seq },
  { "++", (W)uhs_fun_append }, { "!!", (W)uhs_fun_index },
  { "head", (W)uhs_fun_head }, { "tail", (W)uhs_fun_tail },
  { "null", (W)uhs_fun_null }, { "length", (W)uhs_fun_length },
  { "reverse", (W)uhs_fun_reverse }, { "concat", (W)uhs_fun_concat },
  { "map", (W)uhs_fun_map }, { "filter", (W)uhs_fun_filter },
  { "concatMap", (W)uhs_fun_concatmap }, { "foldr", (W)uhs_fun_foldr },
  { "and", (W)uhs_fun_andlist }, { "or", (W)uhs_fun_orlist },
  { "fst", (W)uhs_fun_fst }, { "snd", (W)uhs_fun_snd },
  { "show", (W)uhs_fun_show }, { "error", (W)uhs_fun_error },
  { "undefined", (W)uhs_undefined_node }, { "ord", (W)uhs_fun_ord },
  { "chr", (W)uhs_fun_chr }, { "fromEnum", (W)uhs_fun_fromEnum },
  { "toEnum", (W)uhs_fun_toEnum }, { "print", (W)uhs_fun_print },
  { "putStr", (W)uhs_fun_putstr }, { "putStrLn", (W)uhs_fun_putstrln },
  { "putChar", (W)uhs_fun_putchar }, { "getLine", (W)uhs_fun_getline },
  { "getChar", (W)uhs_fun_getchar }, { "return", (W)uhs_fun_return },
  { ">>=", (W)uhs_fun_bind }, { ">>", (W)uhs_fun_then }, { "fmap", (W)uhs_fun_fmap },
  { "enumFrom", (W)uhs_fun_enumfrom }, { "enumFromTo", (W)uhs_fun_enumfromto },
  { "enumFromThen", (W)uhs_fun_enumfromthen },
  { "enumFromThenTo", (W)uhs_fun_enumfromthento },
  { "hostArgs", (W)uhs_fun_hostArgs }, { "hostExit", (W)uhs_fun_hostExit },
  { "hostEnv", (W)uhs_fun_hostEnv }, { "hostRead", (W)uhs_fun_hostRead },
  { "hostExists", (W)uhs_fun_hostExists },
  { "hostWrite", (W)uhs_fun_hostWrite }, { "hostError", (W)uhs_fun_hostError },
  { "hostCommand", (W)uhs_fun_hostCommand }
};

W uhs_builtin(const char *name) {
  /* The mapping is immutable. Generated code repeatedly asks for the same
     names, but the caller's string need not have static lifetime. */
  static const UhsBuiltinName *cache[256];
  unsigned hash = 0;
  if (!name) return 0;
  for (const unsigned char *p = (const unsigned char *)name; *p; ++p) hash = hash*33u + *p;
  const UhsBuiltinName **slot = &cache[hash & 255];
  if (*slot && !strcmp(name,(*slot)->name)) return (*slot)->value;
  for (size_t i = 0; i < sizeof(uhs_builtins) / sizeof(uhs_builtins[0]); i++)
    if (!strcmp(name,uhs_builtins[i].name)) {
      *slot = &uhs_builtins[i];
      return (*slot)->value;
    }
  return 0;
}

void uhs_print_int(int64_t i) { printf("%lld", (long long)i); }
void uhs_print_double(double d) { printf("%.16g", d); }
void uhs_print_char(uint32_t c) {
  if (c < 0x80) putchar((int)c);
  else if (c < 0x800) { putchar(0xC0 | (c >> 6)); putchar(0x80 | (c & 63)); }
  else if (c < 0x10000) {
    putchar(0xE0 | (c >> 12)); putchar(0x80 | ((c >> 6) & 63)); putchar(0x80 | (c & 63));
  } else {
    putchar(0xF0 | (c >> 18)); putchar(0x80 | ((c >> 12) & 63));
    putchar(0x80 | ((c >> 6) & 63)); putchar(0x80 | (c & 63));
  }
}
void uhs_print_str(const char *s) { fputs(s, stdout); }
void uhs_write_string(const char *s, size_t n) { fwrite(s, 1, n, stdout); }

/* getChar and getLine consume exactly one Unicode scalar at a time. An
   incomplete last character is invalid input, not a successful short read. */
int64_t uhs_read_char(void) { return uhs_read_scalar(stdin); }

static int64_t uhs_read_scalar(FILE *stream) {
  int64_t c = uhs_decode_scalar(stream);
  if (c == -2) uhs_die("invalid UTF-8 in input");
  if (c < -2) uhs_die("input read failed");
  return c;
}

static int64_t uhs_decode_scalar(FILE *stream) {
  int first = fgetc(stream);
  uint32_t value, minimum;
  int remaining;
  if (first == EOF) return ferror(stream) ? -3 : -1;
  if (first < 0x80) return first;
  if (first >= 0xc2 && first <= 0xdf) {
    value = first & 31; remaining = 1; minimum = 0x80;
  } else if (first >= 0xe0 && first <= 0xef) {
    value = first & 15; remaining = 2; minimum = 0x800;
  } else if (first >= 0xf0 && first <= 0xf4) {
    value = first & 7; remaining = 3; minimum = 0x10000;
  } else {
    return -2;
  }
  while (remaining-- > 0) {
    int byte = fgetc(stream);
    if (byte < 0x80 || byte > 0xbf) return ferror(stream) ? -3 : -2;
    value = (value << 6) | (uint32_t)(byte & 63);
  }
  if (value < minimum || value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff))
    return -2;
  return value;
}

void uhs_exit(int code) { fflush(stdout); exit(code); }

static int uhs_argc_v = 0;
static char **uhs_argv_v = 0;
int uhs_argc_(void) { return uhs_argc_v; }
const char *uhs_argv_(int i) { return uhs_argv_v[i]; }

/* ---------------- startup ---------------- */

void uhs_init(UhsRT *rt) {
  for (int i = 1; i < UHS_MAX_AR; ++i)
    uhs_info_pap[i] = (UhsInfo){0,TAG_PAP,(uint8_t)(i+1),(uint16_t)i,"PAP"};
  uhs_std[0] = (UhsStream){NULL,stdin,1,0,0,1,0};
  uhs_std[1] = (UhsStream){NULL,stdout,0,1,0,1,0};
  uhs_std[2] = (UhsStream){NULL,stderr,0,1,0,1,0};
  rt->to = NULL;
  rt->heapW = uhs_heapW;
  rt->alloced = 0;
  uhs_from = (W *)malloc((uhs_heapW + 16) * sizeof(W));
  if (!uhs_from) uhs_die("out of memory");
  W *stack = (W *)malloc(uhs_stackW * sizeof(W));
  if (!stack) uhs_die("out of memory (stack)");
  rt->hp = uhs_from;
  rt->hpLim = uhs_from + uhs_heapW;
  rt->from = uhs_from;
  rt->node = 0;
  rt->val = 0;
  for (size_t i = 0; i < UHS_MAX_AR; i++) {
    rt->ar[i] = 0;
    rt->ar2[i] = 0;
  }
  rt->arp = rt->ar;
  rt->roots = 0;
  rt->trap = NULL;
  rt->pending = (UhsFrame){ NULL, NULL, 0 };
  rt->pending_cap = 0;
  rt->force_last = NULL;
  rt->force_last_count = 0;
  uhs_fold_steps = NULL;
  uhs_byte_maps = NULL;
  rt->frames = &rt->pending;
  rt->tail_call = 0;
  rt->tail_fn = 0;
  rt->tail_arg = 0;
  rt->spBase = stack + uhs_stackW;
  rt->sp = rt->spBase;
  rt->spLim = stack;
  rt->statics = 0;
  uhs_register_static(uhs_pi);
  uhs_register_static(uhs_empty_text);
  uhs_register_static(uhs_empty_bytes);
}

void uhs_register_static(W *cell) {
  struct UhsStatics *s;
  if (!cell) uhs_die("null static root registration");
  s = (struct UhsStatics *)malloc(sizeof(*s));
  if (!s) uhs_die("out of memory (static root registration)");
  s->cell = cell;
  s->next = uhs_statics_list;
  uhs_statics_list = s;
}

int uhs_main(int argc, char **argv, UhsRT *rt) {
#ifdef UHS_STATS
  atexit(uhs_stats);
#endif
  uhs_argc_v = argc;
  uhs_argv_v = argv;
  uhs_init(rt);
  return 0;  /* generated main takes over */
}
