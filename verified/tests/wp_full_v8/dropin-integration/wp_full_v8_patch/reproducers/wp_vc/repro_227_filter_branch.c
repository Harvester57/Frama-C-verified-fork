/*@
  \wp::strategy Fast: \prover("Alt-Ergo",2);
  \wp::strategy Filt: \tactic("Wp.filter", \goal(_), \children(Fast));
*/
/*@ requires -1000 <= a <= 1000;
    assigns \nothing;
    ensures \result >= 0;
*/
int f(int x, int a) {
  int y;
  if (x > 0) y = a * a; else y = -1;
  return y;
}