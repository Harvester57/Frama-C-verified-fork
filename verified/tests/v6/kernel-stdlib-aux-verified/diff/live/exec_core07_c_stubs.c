#define _POSIX_C_SOURCE 200809L
#include <ctype.h>
#include <stdio.h>
#include <strings.h>

int main(void) {
  int c = strcasecmp("a", "b");
  int b_nl = isblank('\n');
  int b_sp = isblank(' ');
  int x = 0;
  int r = sscanf("% 42", "%% %d", &x);
  if (c < 0 && b_nl == 0 && b_sp != 0 && r == 1 && x == 42) {
    printf("EXEC_OK KSA_LIBC_CORE_07\n");
    return 0;
  }
  return 1;
}
