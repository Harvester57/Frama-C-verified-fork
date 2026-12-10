/* BMEM-07 / GitHub issue #55 (Soundness):
 * builtins_malloc.ml:806-810 (realloc_imprecise_weakest)
 * Ignores _bases completely, allocates/reuses the weakest malloc base with
 * only UNINITIALIZED, never copies old data, and then frees _bases.
 * Reading *q after realloc reads UNINITIALIZED and turns valid code into dead code.
 */
#include <stdlib.h>

int res = 0;
int reached = 0;

int main(void) {
  int *p = malloc(sizeof(int));
  if (!p) return 0;
  *p = 42;
  //@ eva_allocate imprecise;
  int *q = realloc(p, 2 * sizeof(int));
  if (!q) return 0;
  res = *q;
  reached = 1;
  return res;
}
