#include <stddef.h>
#include <stdio.h>

int main(void) {
  size_t sz = 1;
  sscanf("42", "%zu", &sz);
  /*@ assert ctl_stale_sz: sz == 1; */
  return 0;
}
