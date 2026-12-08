/* Issue #221: cfgWP.ml converts switch case constants with signed Z.to_int64,
 * crashing with uncaught Z.Overflow on 0xFFFFFFFFFFFFFFFFULL. */
/*@ ensures \result == 1 || \result == 2; */
int f(unsigned long long u) {
  int r = 0;
  switch (u) {
  case 0xFFFFFFFFFFFFFFFFULL:
    r = 1;
    break;
  default:
    r = 2;
    break;
  }
  return r;
}
