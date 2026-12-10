#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <string.h>

int main(void) {
  char src[4] = {'a', 'b', 'c', 'd'};
  char dst[8] = {0};
  volatile size_t n = 4;
  char *p = stpncpy(dst, src, n);
  char cat[12] = "hi";
  strncat(cat, src, n);
  if (p == dst + 4 && strlen(cat) == 6 && strcmp(cat, "hiabcd") == 0) {
    printf("EXEC_OK KSA_LIBC_CORE_03\n");
    return 0;
  }
  return 1;
}
