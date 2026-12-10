#include <__fc_builtin.h>

int src = -1;
int k;

int main(void) {
  k = 1;
  Frama_C_dump_each();
  return k + src;
}
