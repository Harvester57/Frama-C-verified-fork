#include <stdio.h>
#include <stdlib.h>

static int g = 0;

int main(void) {
  g = 42;
  int *p = (int *)malloc(sizeof(int));
  if (!p) return 1;
  *p = g;
  int ok = (*p == 42 && g == 42);
  free(p);
  if (ok) {
    printf("EXEC_OK KSA_ANA_06\n");
    return 0;
  }
  return 1;
}
