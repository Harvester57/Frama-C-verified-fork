/* Control for issue #19: affine induction variable in a counted loop.

   Concretely: i steps from 0 by 3 while i < 50 (17 iterations), and j starts
   at 5 and steps by 2 each iteration, ending at 5 + 34 = 39.

   cvalue alone widens j to unbounded positive integers (leaving ok == 1
   Unknown); both native gauges and verified-gauges prove 5 <= j <= 39
   (ok == 1 Valid) via extract_lval. */
int main(void) {
  int j = 5;
  for (int i = 0; i < 50; i += 3) {
    j += 2;
  }
  int ok = (5 <= j && j <= 39);
  /*@ assert ok == 1; */
  return ok;
}
