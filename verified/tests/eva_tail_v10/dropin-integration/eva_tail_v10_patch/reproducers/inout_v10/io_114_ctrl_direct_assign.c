#include <__fc_builtin.h>

int g, sink;

int main(void) {
  sink = g;
  Frama_C_dump_each();
  return sink;
}
