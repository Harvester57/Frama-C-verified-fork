#include <stdio.h>

int main(void) {
  char buf[8];
  buf[1] = 'Z';
  sscanf("hello", "%c", buf);
  /*@ assert ctl_single_c: buf[1] == 'Z'; */
  return 0;
}
