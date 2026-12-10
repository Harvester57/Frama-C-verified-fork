#include "__fc_builtin.h"
int main(void) {
  double one = 1.0;
  double b = 1e16;
  double a = b + one;
  int r = 0;
  Frama_C_domain_show_each(a, b);
  if (a > b) r = 1; else r = 2;
  Frama_C_show_each(r);
  return r;
}
