/* Control for issue 59 (free).
   Concretely true: t[i] = p is read back before p is freed, so r == p.
   The cvalue domain alone only knows t[i] in {NULL; p}; the assertion
   needs the symbolic location t[i] -> {p}. Both the native and the
   verified domains prove it, and the free that follows the read does not
   produce any alarm on the read. */
#include <stdlib.h>
volatile int nd;
int *t[2];
int i;
int main(void) {
  i = nd ? 0 : 1;
  int *p = malloc(sizeof(int));
  if (!p) return 0;
  *p = 3;
  t[0] = 0; t[1] = 0;
  t[i] = p;
  int *r = t[i];
  /*@ assert kept_r: r == p; */
  free(p);
  return 0;
}
