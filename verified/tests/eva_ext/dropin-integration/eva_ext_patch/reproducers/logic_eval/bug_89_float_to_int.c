volatile int nondet;
int main(void) {
  double d = nondet ? 0.0 : 3e9;
  /*@ check c: (int)d >= 0; */
  return (d > 0.0);
}
