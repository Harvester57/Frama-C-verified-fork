#include <stdlib.h>

/*@ ensures not_freeable: !\freeable(\old(p)); */
void release(int *p) {
  free(p);
}

int main(void) {
  int *q = malloc(sizeof(int));
  if (!q) return 0;
  release(q);
  return 1;
}
