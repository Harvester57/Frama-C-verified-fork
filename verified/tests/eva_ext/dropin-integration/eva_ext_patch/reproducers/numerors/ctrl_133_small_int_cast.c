#include <__fc_builtin.h>
int main(void) {
  int i = 42;
  float f = (float)i;
  Frama_C_domain_show_each(f);
  return 0;
}
