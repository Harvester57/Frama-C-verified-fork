/* Control / regression test for Cil.constFoldBinOp LAnd/LOr folding (#210):
 * - (x == 1) && 0 must evaluate to 0 (must NOT fold to (x == 1) != 0)
 * - (x == 1) && 1, 0 || (x == 1), (x == 1) || 0 must preserve 0/1 semantics
 *   without wrapping already-boolean comparisons in redundant != 0.
 * - (x == 1) || 1 must evaluate to 1.
 */
int main(void) {
  int x1 = 1;
  int x0 = 0;
  int a1 = (x1 == 1) && 0;
  int a0 = (x0 == 1) && 0;
  int b1 = (x1 == 1) && 1;
  int b0 = (x0 == 1) && 1;
  int c1 = 0 || (x1 == 1);
  int c0 = 0 || (x0 == 1);
  int d1 = (x1 == 1) || 0;
  int d0 = (x0 == 1) || 0;
  int e1 = (x1 == 1) || 1;
  int e0 = (x0 == 1) || 1;
  /*@ assert a1 == 0 && a0 == 0 && b1 == 1 && b0 == 0
          && c1 == 1 && c0 == 0 && d1 == 1 && d0 == 0
          && e1 == 1 && e0 == 1; */
  return a1 + a0 + b1 + b0 + c1 + c0 + d1 + d0 + e1 + e0;
}
