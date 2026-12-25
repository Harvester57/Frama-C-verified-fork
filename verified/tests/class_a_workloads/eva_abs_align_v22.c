/* Workload exercising Eva_gap_core_rocq.api_base_alignof_abs (base.ml:162)
   and Eva_infra_core_rocq (api_range_lower_bound_opt,
   api_range_upper_bound_opt, api_need_cast_ptr, api_need_cast_ulong_to_ptr).
   Run: frama-c -no-unicode -eva -warn-unaligned-pointer -absolute-valid-range 0x1000-0x2000 eva_abs_align.c */

#include <stdint.h>

typedef struct {
  int x;
  int y;
} Point;

volatile int vn;

int main(void) {
  Point p = { 1, 2 };
  int sum = 0;
  int n = vn;
  if (n < 0 || n > 10) return 0;

  /* Loop triggering WTO LoopHead priority */
  for (int i = 0; i < n; i++) {
    p.x += i;
    sum += p.x + p.y;
  }

  /* Absolute valid range + pointer alignment + int<->ptr & ptr<->ptr casts */
  volatile unsigned char *raw = (volatile unsigned char *)0x1000UL;
  volatile int *ip = (volatile int *)raw;
  /*@ assert \valid(ip); */
  /*@ assert \aligned(ip, 4); */
  *ip = sum;
  int readback = *ip;

  uintptr_t addr = (uintptr_t)ip;
  volatile short *sp = (volatile short *)addr;
  short s = *sp;

  /* Uninitialized pointer bit-copies exercising Eval_typ.need_cast
     (api_need_cast_ptr and api_need_cast_ulong_to_ptr): exact copy avoids
     initialization alarms whereas forcing a cast emits initialization alarms. */
  int *p_uninit;
  void *vp;
  unsigned long ul;
  if (n > 0) {
    vp = (void *)p_uninit;
    ul = (unsigned long)vp;
    (void)ul;
  }

  return readback + (int)s;
}
