#include <math.h>
double g;
int main(double x) {
  int a = isnan(x);
  int b = isinf(x);
  int c = isnan(g);
  /*@ assert a == 0; */
  /*@ assert b == 0; */
  /*@ assert c == 0; */
  return a + b + c;
}
