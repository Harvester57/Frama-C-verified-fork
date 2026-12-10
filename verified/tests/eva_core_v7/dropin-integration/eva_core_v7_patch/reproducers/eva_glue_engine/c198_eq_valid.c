#include <stdlib.h>
int main(void) {
  int *p = malloc(sizeof(int));
  if (!p) return 0;
  *p = 7;
  int *q = p;
  int v = *q;
  free(p);
  return v;
}
