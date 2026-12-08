/* Issue #200: Cil.constFold absorbing rules (0 * e, 0 << e, 0 & e) discard
 * subexpression e even when e has UB (division by zero / negative shift). */
volatile int sel;

int main(void) {
  int y = 0;
  int r = 0;
  if (sel == 0) r = 0 * (y / 0);
  else if (sel == 1) r = 0 << (y - 1);
  else r = 0 & (y % 0);
  return r;
}
