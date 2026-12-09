#include <string.h>
int test_float(void) {
  double a = 0.0;
  double b = -0.0;
  int r = memcmp(&a, &b, sizeof(double));
  //@ assert r == 0;
  return r;
}
int main(void) {
  return test_float() != 0 ? 1 : 0;
}
