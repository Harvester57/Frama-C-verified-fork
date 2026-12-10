#include <__fc_builtin.h>
int main(void) {
  double half = 0.5;
  float c = (float)half;
  Frama_C_domain_show_each(c);
  return 0;
}
