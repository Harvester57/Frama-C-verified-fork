#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <string.h>
#include <time.h>

int main(void) {
  struct tm t;
  memset(&t, 0, sizeof t);
  t.tm_year = 120;
  t.tm_mday = 1;
  char buf[16] = {0};
  size_t n0 = strftime(buf, 0, "%Y", &t);
  size_t n1 = strftime(buf, sizeof buf, "%Y", &t);
  if (n0 == 0 && n1 == 4 && strcmp(buf, "2020") == 0) {
    printf("EXEC_OK KSA_POSIX_01\n");
    return 0;
  }
  return 1;
}
