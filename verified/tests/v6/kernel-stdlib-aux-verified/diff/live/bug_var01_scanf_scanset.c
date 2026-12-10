#include <stdio.h>

int main(void) {
  char buf1[8];
  char buf2[8];
  buf1[1] = 'Z';
  buf2[1] = 'Z';
  sscanf("hello", "%[a-z]", buf1);
  sscanf("hello", "%4c", buf2);
  /*@ assert bug_scanset: buf1[1] == 'Z'; */
  /*@ assert bug_4c: buf2[1] == 'Z'; */
  return 0;
}
