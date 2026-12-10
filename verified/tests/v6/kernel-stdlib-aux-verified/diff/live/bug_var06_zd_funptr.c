#include <stdio.h>
#include <sys/types.h>

int main(void) {
  ssize_t ss = 1;
  sscanf("42", "%zd", &ss);
  /*@ assert bug_stale_ss: ss == 1; */
  return 0;
}
