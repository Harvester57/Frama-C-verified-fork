volatile int nondet;
int main(void) {
  double x = nondet ? 0.0 : (0.0 / 0.0);
  int lt = (x < 1.0);
  if (!lt) {
    /*@ assert \false; */
    int y = 1 / 0;
    return y;
  }
  return 0;
}
