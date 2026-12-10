volatile int nondet;
int main(void) {
  int x = nondet ? 1 : 0;
  /*@ assert a: \forall integer i; x == 0; */
  /*@ check c: x == 0; */
  return x;
}
