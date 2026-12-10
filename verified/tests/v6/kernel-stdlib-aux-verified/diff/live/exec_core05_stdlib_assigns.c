#define _XOPEN_SOURCE 700
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  unsigned short s[3] = {1, 2, 3};
  (void)nrand48(s);
  int changed = (s[0] != 1 || s[1] != 2 || s[2] != 3);
  char e1[64], e2[64];
  strncpy(e1, strerror(ENOENT), sizeof(e1) - 1);
  e1[sizeof(e1) - 1] = '\0';
  strncpy(e2, strerror(EINVAL), sizeof(e2) - 1);
  e2[sizeof(e2) - 1] = '\0';
  if (changed && strcmp(e1, e2) != 0) {
    printf("EXEC_OK KSA_LIBC_CORE_05\n");
    return 0;
  }
  return 1;
}
