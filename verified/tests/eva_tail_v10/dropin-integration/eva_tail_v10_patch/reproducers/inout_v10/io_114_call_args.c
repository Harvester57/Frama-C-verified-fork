#include <__fc_builtin.h>

int g, h, sink;

void f(int a) {
  sink = a;
}

int main(void) {
  void (*fp)(int) = f;
  f(g);
  fp(h);
  Frama_C_dump_each();
  return sink;
}
