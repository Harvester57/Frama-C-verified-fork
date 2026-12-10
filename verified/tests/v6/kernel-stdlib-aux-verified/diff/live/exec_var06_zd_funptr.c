#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <sys/types.h>

int main(void) {
  ssize_t ss = 1;
  int r1 = sscanf("42", "%zd", &ss);
  int x = 1;
  int (*fp)(const char *, const char *, ...) = sscanf;
  int r2 = fp("42", "%d", &x);
  if (r1 == 1 && ss == 42 && r2 == 1 && x == 42) {
    printf("EXEC_OK KSA_VAR_06\n");
    return 0;
  }
  return 1;
}
