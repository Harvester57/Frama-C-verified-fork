#include <math.h>
double g;
int main(double x) {
  int a = isnan(x);
  /*@ assert a == 0; */
  return a;
}
