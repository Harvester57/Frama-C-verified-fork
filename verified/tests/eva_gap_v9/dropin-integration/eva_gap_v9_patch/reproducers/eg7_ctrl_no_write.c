#include <__fc_builtin.h>

volatile int v;
int r;

void f(void) {
  r = v;
  Frama_C_dump_each();
}

int main(void) {
  f();
  return r;
}
