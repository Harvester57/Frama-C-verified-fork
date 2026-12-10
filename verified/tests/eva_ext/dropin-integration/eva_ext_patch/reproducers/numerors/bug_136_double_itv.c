#include "__fc_builtin.h"
int main(void) {
  float f = 0.1f;
  double b = f;
  double x = Frama_C_double_interval(0.0, b);
  double y = Frama_C_double_interval(0.0, 0.5);   /* control: exact bounds */
  Frama_C_domain_show_each(b, x, y);
  return 0;
}
