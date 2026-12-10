#include <stdlib.h>
int res = 0;
int main(void) {
  int *p = malloc(sizeof(int));
  if (!p) return 0;
  *p = 42;
  int *q = realloc(p, 2 * sizeof(int));
  if (!q) return 0;
  res = *q;
  /*@ assert res == 42; */
  free(q);
  return res;
}
