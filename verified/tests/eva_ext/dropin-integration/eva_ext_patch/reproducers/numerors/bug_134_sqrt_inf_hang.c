#include "__fc_builtin.h"
#include <math.h>
int main(void) {
  double x = Frama_C_double_interval(0.0, 1.0);
  double y = x * 3.0;
  Frama_C_domain_show_each(y);
  double s = sqrt(y);
  Frama_C_domain_show_each(s);
  return 0;
}
