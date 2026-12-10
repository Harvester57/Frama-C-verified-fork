#include <stdio.h>
#include <string.h>

int main(void) {
  char out[16];
  int n1 = snprintf(out, sizeof out, "%.*s", -1, "hello");
  int ok1 = (n1 == 5 && strcmp(out, "hello") == 0);
  int n2 = snprintf(out, sizeof out, "%.*s", 0, "hello");
  int ok2 = (n2 == 0 && out[0] == '\0');
  int x = 77;
  int r = sscanf("abc", "%d", &x);
  int ok3 = (r == 0 && x == 77);
  if (ok1 && ok2 && ok3) {
    printf("EXEC_OK KSA_VAR_03\n");
    return 0;
  }
  return 1;
}
