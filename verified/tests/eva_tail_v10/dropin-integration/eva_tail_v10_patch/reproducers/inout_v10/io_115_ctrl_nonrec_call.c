#include <__fc_builtin.h>

int g;

void set_val(int *p) {
  *p = -7;
}

int main(void) {
  int m;
  set_val(&m);
  g = m;
  Frama_C_dump_each();
  return g;
}
