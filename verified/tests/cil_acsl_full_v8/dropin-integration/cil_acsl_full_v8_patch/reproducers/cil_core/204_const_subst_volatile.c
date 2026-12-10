/* Issue #204: substitute_const_globals (-constfold) folds const volatile globals. */
#include "../show.h"
const volatile int hw = 5;
int read_hw(void) { return hw; }
int main(void)
{
  SHOW(h, read_hw());
  return 0;
}
