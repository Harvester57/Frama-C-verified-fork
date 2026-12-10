#include <stdio.h>

static char fmt1[10] = "abcd";
static char fmt2[10] = "abcd";
static const char cfmt[10] = "abcd";

int main(void) {
  int x = 1;
  int n = 0;
  char out[16];
  fmt1[0] = '%';
  fmt1[1] = 'd';
  fmt1[2] = '\0';
  int r1 = sscanf("42", fmt1, &x);
  fmt2[2] = '%';
  fmt2[3] = 'n';
  fmt2[4] = '\0';
  int r2 = snprintf(out, sizeof out, fmt2, &n);
  int r3 = sscanf("42", cfmt);
  if (r1 == 1 && x == 42 && r2 == 2 && n == 2 && r3 == 0) {
    printf("EXEC_OK KSA_VAR_02\n");
    return 0;
  }
  return 1;
}
