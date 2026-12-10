#include <stdlib.h>
int main(void) {
  int *p = calloc(4, sizeof(int));
  if (!p) return 0;
  /*@ assert p[0] == 0; */
  free(p);
  return 1;
}
