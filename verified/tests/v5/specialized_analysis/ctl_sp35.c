volatile double one = 1.0;
int main(void) {
  double a = 1.0 / 2.0;
  double b = a;
  double ref = one / 2.0;
  return (b == ref);
}
