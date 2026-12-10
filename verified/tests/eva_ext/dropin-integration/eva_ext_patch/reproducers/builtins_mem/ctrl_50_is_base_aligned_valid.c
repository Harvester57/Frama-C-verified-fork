#include <__fc_builtin.h>
int Frama_C_is_base_aligned(const void *p, size_t align);
int main(void) {
  int x = 1;
  int r = Frama_C_is_base_aligned(&x, 4);
  /*@ assert r == 1; */
  return r;
}
