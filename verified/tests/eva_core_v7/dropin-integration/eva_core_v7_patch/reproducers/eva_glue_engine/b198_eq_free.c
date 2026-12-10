#include <stdlib.h>
volatile int nd;
int x;
int main(void) {
  int *p = nd ? malloc(sizeof(int)) : &x;
  if (!p) return 0;
  int *q = p;
  if (p != &x) free(p);
  int *r = q;
  int ok = (r == p);
  return ok;
}
