/* Issue #203: substitute_const_globals (-constfold) replaces non-constant and
   out-of-bounds indexed reads of const globals by 0. */
#include "../show.h"
const int tab[3] = { 10, 20, 30 };
const int m2[2][2] = { { 1, 2 }, { 3, 4 } };
volatile int nd;
int oob(void) { return tab[5]; }
int main(void)
{
  int j = 1;
  SHOW(a, tab[j]);
  SHOW(c, m2[1][j]);
  if (nd) return oob();
  return 0;
}
