#include <stdio.h>

struct S { int x; int y; };

int main(void) {
  struct S s = {0, 0};
  int *p = &s.x;
  int a = (s.x = 1);
  int b = (*p = 2);
  if (a == 1 && b == 2 && s.x == 2 && a + b == 3) {
    printf("EXEC_OK KSA_ANA_02\n");
    return 0;
  }
  return 1;
}
