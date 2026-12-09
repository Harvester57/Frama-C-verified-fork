volatile double one = 1.0;
int main(void) {
  double a = 1.0 / 3.0;
  double b = a;
  double ref = one / 3.0;
  return (b == ref);
}
