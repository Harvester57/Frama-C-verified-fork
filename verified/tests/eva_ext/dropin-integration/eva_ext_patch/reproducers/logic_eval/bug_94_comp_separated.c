volatile int nondet;
int x;
int main(void) {
  int c = nondet;
  /*@ check c: \separated({ &x | integer i; c != 0 }, &x); */
  return c;
}
