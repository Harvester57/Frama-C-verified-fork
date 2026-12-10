volatile int nondet;
int main(void) {
  int n = nondet ? -1 : 5;
  int m = nondet ? 5 : -1;
  int x = 0;
  /*@ check c1: \subset(x, (0 .. n)); */
  /*@ check c2: \subset((0 .. m), (10 .. 20)); */
  return x;
}
