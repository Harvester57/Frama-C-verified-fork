#include <stdio.h>
#include <string.h>

int main(void) {
  char buf[4] = {0, 0, 0, 0};
  memset(buf, 0xFF, 4);
  void *p = memchr(buf, 0xFF, 4);
  if ((unsigned char)buf[0] == 0xFF && p == (void *)buf) {
    printf("EXEC_OK KSA_LIBC_CORE_01\n");
    return 0;
  }
  return 1;
}
