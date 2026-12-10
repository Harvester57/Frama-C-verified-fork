#include "__fc_builtin.h"
int main(void) {
  float f = 0.1f;
  double d = f;
  double g = d - 0.09375;
  float h = (float)g;
  double half = 0.5;
  float c = (float)half;   /* control: exact cast of a singleton */
  Frama_C_domain_show_each(g, h, c);
  Frama_C_show_each(g, h);
  return 0;
}
