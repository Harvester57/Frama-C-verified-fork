#include <string.h>
#include <__fc_builtin.h>
int reached = 0;
int main(void) {
  char b[4] = {1, 2, 3, 4};
  size_t n = Frama_C_size_t_interval(2, 4);
  memset(b, 0, n);
  reached = 1;
  /*@ assert b[0] == 0 && b[1] == 0; */
  return b[0] + reached;
}
