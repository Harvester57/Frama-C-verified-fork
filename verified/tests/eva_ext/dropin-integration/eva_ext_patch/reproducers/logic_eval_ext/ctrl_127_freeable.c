#include <stdlib.h>

/*@ ensures still_freeable: \freeable(\old(p)); */
void keep(int *p) {
  *p = 0;
}

int main(void) {
  int *q = malloc(sizeof(int));
  if (!q) return 0;
  keep(q);
  free(q);
  return 1;
}
