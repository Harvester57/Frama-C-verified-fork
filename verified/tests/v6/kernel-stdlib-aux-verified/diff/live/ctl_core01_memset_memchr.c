#include <string.h>

int f_memset_ctrl(void) {
  char buf[4] = {0, 0, 0, 0};
  memset(buf, 0x7F, 4);
  int x = buf[0];
  /*@ check ctl_false_unproved: \false; */
  return x;
}
