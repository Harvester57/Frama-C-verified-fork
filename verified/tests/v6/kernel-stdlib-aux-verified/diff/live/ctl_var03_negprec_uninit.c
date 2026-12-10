#include <stdio.h>

int main(void) {
  int x = 77;
  printf("%.*s", 0, "hello");
  int r = sscanf("123", "%d", &x);
  /*@ assert ctl_init_x: \initialized(&x); */
  return (r == 1) ? 0 : 1;
}
