#include "__fc_builtin.h"
int main(void) {
  float f = 1.00000005960464477539062500000000001f;
  float h = 1.000000059604644775390625f;
  float c = 1.5f;   /* control: exact literal; h is the tie, also sound */
  Frama_C_domain_show_each(f, h, c);
  Frama_C_show_each(f, h);
  return 0;
}
