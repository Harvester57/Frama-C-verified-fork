#include <math.h>
#include <__fc_builtin.h>
int main(void) {
  double x = 9.0;
  double r = sqrt(x);
  Frama_C_domain_show_each(r);
  return 0;
}
