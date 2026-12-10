volatile int nondet;
int main(void) {
  double d = nondet ? 0.0 : 100.0;
  /*@ check c: (int)d >= 0; */
  return (int)d;
}
