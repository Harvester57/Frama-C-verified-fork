#include "__fc_builtin.h"
int main(void) {
  double l = Frama_C_double_interval(0.0, 4.0);
  double r = Frama_C_double_interval(0.0, 1.0);
  double d = l - r;
  Frama_C_domain_show_each(d);
  return 0;
}
