#include <__fc_builtin.h>

int main(void) {
  int x = Frama_C_interval(0, 5);
  int r = 0;
  if (x * x - 3 * x + 2) {
    r = x;
  }
  return r;
}
