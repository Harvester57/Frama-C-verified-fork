#include <__fc_builtin.h>
int main(void) {
  int x = Frama_C_interval(0, 10);
  int r = x - x;
  /*@ assert r == 0; */
  return r;
}
