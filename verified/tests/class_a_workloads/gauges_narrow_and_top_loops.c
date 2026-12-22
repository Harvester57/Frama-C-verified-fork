/* Genuine C99 workload exercising verified-gauges narrow and top_preserve_loops:
     - api_gauges_narrow_checked (Verified_gauges.Domain.narrow on distinct
       formal-parameter states produced by two complete behavior sets)
     - api_gauges_top_preserve_loops (Verified_gauges.Domain.kill_ploc on
       Precise_locs.loc_top from an unknown pointer passed to assigns *p)

   Target CLI:
     frama-c -no-unicode -eva -eva-domains cvalue,verified-gauges \
       -eva-warn-key assigns:missing=warning \
       -eva-msg-key d-verified-gauges gauges_narrow_and_top_loops.c
*/

#include <stdint.h>

volatile int nondet_ctrl;

/*@
  assigns \nothing;
  behavior b_pos_x:
    assumes x >= 0;
    ensures a >= 2 && a <= 10;
  behavior b_neg_x:
    assumes x < 0;
    ensures a >= 4 && a <= 12;
  behavior b_pos_y:
    assumes y >= 0;
    ensures b >= 3 && b <= 11;
  behavior b_neg_y:
    assumes y < 0;
    ensures b >= 5 && b <= 15;
  complete behaviors b_pos_x, b_neg_x;
  complete behaviors b_pos_y, b_neg_y;
*/
extern int gauge_spec_narrow(int x, int y, int a, int b);

extern int *get_top_ptr(void);

/*@ assigns *p \from \nothing; */
extern void clobber_target(int *p);

int main(void) {
  int x = nondet_ctrl;
  int y = nondet_ctrl;
  int a = nondet_ctrl;
  int b = nondet_ctrl;
  if (a < 0 || a > 20) a = 5;
  if (b < 0 || b > 20) b = 7;

  /* Two complete behavior sets refine distinct tracked formals (a vs b),
     forcing verified-gauges Domain.narrow on strictly different states. */
  int res = gauge_spec_narrow(x, y, a, b);

  /* Unknown pointer from unspecified extern carries Base.SetLattice.Top, so
     clobber_target(top_p) triggers kill_ploc -> Error_Top -> top_preserve_loops. */
  int *top_p = get_top_ptr();
  int acc = 0;
  for (int i = 0; i < 12; i++) {
    acc += i;
    if (nondet_ctrl == 7) {
      clobber_target(top_p);
    }
  }

  return res + a + b + acc;
}
