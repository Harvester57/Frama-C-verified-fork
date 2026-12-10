#include <stdlib.h>

int main(void) {
  unsigned short s[3] = {1, 2, 3};
  long r = nrand48(s);
  /*@ assert bug_nrand48_unchanged: s[0] == 1 && s[1] == 2 && s[2] == 3; */
  (void)r;
  return 0;
}
