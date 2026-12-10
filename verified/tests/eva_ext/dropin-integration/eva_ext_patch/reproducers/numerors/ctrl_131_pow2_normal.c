#include <__fc_builtin.h>
int main(void) {
  double x = 2.0;
  double y = x * 0.5;
  Frama_C_domain_show_each(y);
  return 0;
}
