#include <__fc_builtin.h>

int g = 5;
int h = 0;

void helper(void) {
  h = g + 1;
}

int main(void) {
  helper();
  Frama_C_dump_each();
  return h;
}
