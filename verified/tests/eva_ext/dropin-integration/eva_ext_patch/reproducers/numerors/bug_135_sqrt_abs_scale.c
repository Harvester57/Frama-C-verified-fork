#include "__fc_builtin.h"
#include <math.h>
int main(void) {
  double a = 1.000001;
  double b = 1.0;
  double x = a - b;
  double s = sqrt(x);
  Frama_C_domain_show_each(s);
  Frama_C_show_each(x, s);
  return 0;
}
