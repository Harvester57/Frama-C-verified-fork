#include <__fc_builtin.h>
void Frama_C_assert(int);
int main(void) {
  int x = 1;
  Frama_C_assert(x);
  return 0;
}
