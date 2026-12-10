volatile int nondet;
int main(void) {
  double x = nondet ? 0.0 : (0.0 / 0.0);
  if ((!(x < 1.0)) == 1) {
    /*@ assert \false; */
    int y = 1 / 0;
    return y;
  }
  return 0;
}
