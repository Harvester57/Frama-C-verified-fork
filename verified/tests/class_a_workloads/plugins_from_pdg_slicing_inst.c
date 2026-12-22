/* Genuine C99 workload exercising From (-deps), PDG (-pdg), Slicing
   (-slice-return), Instantiate (-instantiate), Constant Propagation (-scf),
   and Nonterm (-nonterm) plug-ins on standard C99 code.

   Target CLI:
     (1) frama-c -no-unicode -eva -deps -pdg -slice-return main plugins_from_pdg_slicing_inst.c
     (2) frama-c -no-unicode -instantiate -eva -nonterm -scf plugins_from_pdg_slicing_inst.c
*/

#include <string.h>

/*@
  requires 0 <= n <= 10;
  assigns \nothing;
*/
static int rec_sum(int n) {
  if (n <= 0) return 0;
  return n + rec_sum(n - 1);
}

static double scale_const(double x) {
  const double k = 2.5;
  return x * k + 0.5;
}

int main(void) {
  unsigned char buf_a[8];
  unsigned char buf_b[8];

  memset(buf_a, 0, sizeof(buf_a));
  memset(buf_b, 0, sizeof(buf_b));
  buf_a[0] = 7u;
  buf_b[0] = 7u;

  int eq = memcmp(buf_a, buf_b, sizeof(buf_a));
  int total = rec_sum(4);
  double scaled = scale_const(4.0);
  int unused = total * 3;
  (void)unused;

  return (eq == 0) ? (total + (int)scaled) : -1;
}
