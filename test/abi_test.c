/* Hand-written test of ABI v2.1 (the shape CodeGen emits).
   Program: main = print_int (sum (enumFromTo 1 100) * 2)
   Rules exercised (see LOG.md "RUNTIME ABI v2.1"). */
#include "../rt/uhs.h"
#include <stdio.h>
#include <stdlib.h>

static UhsInfo i_nil   = { 0, 3, 0, 0, "[]" };
static UhsInfo i_cons  = { 0, 2, 2, 2, "(:)" };
static UhsInfo i_ind   = { 0, TAG_IND, 1, 0, "IND" };
static UhsInfo i_bh    = { 0, TAG_BH, 0, 0, "BH" };
static UhsInfo i_thunk_eft  = { 100, TAG_THUNK, 2, 0, "eft-thunk" };
static UhsInfo i_caf_main   = { 101, TAG_THUNK, 0, 0, "main-caf" };

static W caf_main[1] = { (W)&i_caf_main };

static UhsFD fds[300];

static UhsRT rt_val_;
static UhsRT *rt = &rt_val_;
static uint32_t label;

#define NODE (rt->node)
#define VAL (rt->val)
#define DISPATCH(id) do { label = (id); goto run_loop; } while (0)

void uhs_scan_frames(UhsRT *rt, void (*visit)(W*)) {
  W *p = rt->spBase - 1;
  while (p >= rt->sp) {
    uint32_t id = (uint32_t)*p;
    UhsFD fd = fds[id];
    for (uint32_t i = 1; i <= fd.nspills; i++)
      if ((fd.bitmap >> (i - 1)) & 1) visit(p - i);
    p -= fd.nspills + 1;
  }
}

void uhs_run(void) {
  for (;;) {
    switch (label) {

    /* ---------- entry: main CAF ---------- */
    case 101: {
      /* main = print_int (sum (eft 1 100) * 2) */
      W t = uhs_alloc(rt, 3);
      ((W*)t)[0] = (W)&i_thunk_eft;
      ((W*)t)[1] = UHS_MKINT(1);
      ((W*)t)[2] = UHS_MKINT(100);
      rt->sp -= 2;                 /* call frame: [RET_after_sum][arg] */
      rt->sp[1] = 1;
      rt->sp[0] = t;
      DISPATCH(200);               /* entry_sum */
    }

    /* ---------- entry: sum (list); arg at Sp[2] ---------- */
    case 200: {
      rt->sp -= 2;                 /* frame: [RET=1][acc][lst] */
      rt->sp[0] = 0;               /* lst (copy of arg) */
      rt->sp[1] = UHS_MKINT(0);    /* acc */
      rt->sp[0] = rt->sp[2];       /* copy arg into lst slot */
      DISPATCH(300);               /* arg at Sp[2], RET at Sp[3] */
    }

    /* ---------- case loop for sum: lst at Sp[0], acc at Sp[1],
                  RET_after_sum at Sp[2] ---------- */
    case 300: {
      W lst = rt->sp[0];
      if (UHS_ISIMM(lst)) uhs_die("eval imm as list");
      UhsInfo *info = *(UhsInfo **)lst;
      if (info->tag == TAG_IND) {
        W nx = ((W*)lst)[1];
        if (nx == lst) uhs_die("<>");
        rt->sp[0] = nx;
        DISPATCH(300);
      }
      if (info->tag == TAG_THUNK) {
        ((W*)lst)[0] = (W)&i_bh;
        NODE = (W*)lst;
        rt->sp -= 1; rt->sp[0] = 4;   /* eval frame: [RET_eval_list] */
        DISPATCH(100);
      }
      if (info->tag == 3) {           /* nil */
        VAL = rt->sp[1];
        label = (uint32_t)rt->sp[3]; rt->sp += 4;
        DISPATCH(label);
      } else if (info->tag == 2) {    /* cons */
        W h = ((W*)lst)[1], t = ((W*)lst)[2];
        rt->sp[1] = UHS_MKINT(UHS_INTVAL(rt->sp[1]) + UHS_INTVAL(h));
        rt->sp[0] = t;
        DISPATCH(300);
      } else uhs_die("bad case in sum");
    }

    /* ---------- RET_eval_list (4): lst evaluated in VAL ---------- */
    case 4: {
      /* sum's case frame still open below; re-dispatch into the loop */
      DISPATCH(300);
    }

    /* ---------- entry: eft(lo, hi); args at Sp[3..4] ---------- */
    case 201: {
      rt->sp -= 3;                 /* frame: [RET=3][t][hi][lo] */
      rt->sp[0] = 0; rt->sp[1] = 0; rt->sp[2] = 0;
      rt->sp[0] = rt->sp[3];       /* lo */
      rt->sp[1] = rt->sp[4];       /* hi */
      if (UHS_INTVAL(rt->sp[0]) > UHS_INTVAL(rt->sp[1])) {
        W p = uhs_alloc(rt, 1);
        *(UhsInfo **)p = &i_nil;
        VAL = p;
        label = (uint32_t)rt->sp[5]; rt->sp += 6;
        DISPATCH(label);
      }
      {
        W t = uhs_alloc(rt, 3);    /* thunk eft (lo+1) hi */
        ((W*)t)[0] = (W)&i_thunk_eft;
        ((W*)t)[1] = UHS_MKINT(UHS_INTVAL(rt->sp[0]) + 1);
        ((W*)t)[2] = rt->sp[1];
        rt->sp[2] = t;             /* survive next GC */
        W c = uhs_alloc(rt, 3);    /* cons lo t */
        ((W*)c)[0] = (W)&i_cons;
        ((W*)c)[1] = rt->sp[0];
        ((W*)c)[2] = rt->sp[2];
        VAL = c;
        label = (uint32_t)rt->sp[5]; rt->sp += 6;
        DISPATCH(label);
      }
    }

    /* ---------- entry: eft thunk, freevars lo=NODE[1], hi=NODE[2] ---------- */
    case 100: {
      rt->sp -= 2;                 /* frame: [RET_eval_list=4][hi][lo] */
      rt->sp[0] = 0; rt->sp[1] = 0;
      rt->sp[0] = NODE[1]; rt->sp[1] = NODE[2];
      NODE[0] = (W)&i_bh;
      if (UHS_INTVAL(rt->sp[0]) > UHS_INTVAL(rt->sp[1])) {
        W p = uhs_alloc(rt, 1);
        *(UhsInfo **)p = &i_nil;
        NODE[0] = (W)&i_ind; NODE[1] = p;
        VAL = p;
      } else {
        W t = uhs_alloc(rt, 3);
        ((W*)t)[0] = (W)&i_thunk_eft;
        ((W*)t)[1] = UHS_MKINT(UHS_INTVAL(rt->sp[0]) + 1);
        ((W*)t)[2] = rt->sp[1];
        W c = uhs_alloc(rt, 3);
        ((W*)c)[0] = (W)&i_cons;
        ((W*)c)[1] = rt->sp[0];
        ((W*)c)[2] = t;
        NODE[0] = (W)&i_ind; NODE[1] = c;
        VAL = c;
      }
      label = (uint32_t)rt->sp[2]; rt->sp += 3;
      DISPATCH(label);
    }

    /* ---------- RET_after_sum (1): sum result in VAL ---------- */
    case 1: {
      W s = VAL;
      W m = UHS_MKINT(UHS_INTVAL(s) * 2);
      uhs_print_int(UHS_INTVAL(m));
      putchar('\n');
      uhs_exit(0);
    }

    default:
      fprintf(stderr, "bad label %u\n", label);
      uhs_die("bad label");
    }
  run_loop: ;
  }
}

int main(int argc, char **argv) {
  (void)argc; (void)argv;
  uhs_main(argc, argv, rt);
  uhs_register_static(caf_main);
  /* FDs: frame = [RET][everything below until next RET]
     fds[1]: sum call: arg t (ptr, bit0) + sum frame lst(bit1),acc: {3, 3}
     fds[3]: eft call: lo,hi (imm) + t(bit2),hi,lo: {5, 4}
     fds[4]: thunk frame [hi][lo] (imm): {2, 0} */
  fds[1] = (UhsFD){3, 5};   /* [RET][arg(t!)][acc][lst] -> bits 101 */
  fds[3] = (UhsFD){5, 4};   /* [RET][hi][lo][t!][hi][lo] -> bit2 */
  fds[4] = (UhsFD){2, 0};   /* [RET][hi][lo] */
  label = 101;
  uhs_run();
  return 0;
}
