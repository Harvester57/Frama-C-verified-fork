#include <__fc_builtin.h>
int main(void) {
  double d = Frama_C_double_interval(0.0, 1.5);
  Frama_C_domain_show_each(d);
  return 0;
}
