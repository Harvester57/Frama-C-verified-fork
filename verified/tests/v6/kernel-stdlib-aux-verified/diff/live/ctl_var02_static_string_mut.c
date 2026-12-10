#include <stdio.h>

const char cfmt[10] = "abcd";

int main(void) {
  int x = 1;
  sscanf("42", cfmt);
  /*@ assert ctl_const_x: x == 1; */
  return x;
}
