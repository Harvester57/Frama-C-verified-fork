#include <__fc_builtin.h>
int main(void) {
  double a = Frama_C_double_interval(2.0, 3.0);
  double b = Frama_C_double_interval(2.0, 3.0);
  double d = a - b;
  Frama_C_domain_show_each(d);
  return 0;
}
