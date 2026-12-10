#include "__fc_builtin.h"
int main(void) {
  double x = 1e-400;
  double y = x * 3.0;
  Frama_C_domain_show_each(x, y);
  return 0;
}
