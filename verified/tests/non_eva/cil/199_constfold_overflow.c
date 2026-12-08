/* Issue #199: Cil.constFold folds signed UB expressions (INT_MAX+1, INT_MIN/-1,
 * INT_MIN%-1, 1<<31, -INT_MIN, -1<<1) to wrapped constants, silently erasing
 * Eva alarms under -constfold. */
#include <limits.h>

volatile int sel;

int main(void) {
  int r = 0;
  if (sel == 0) r = INT_MAX + 1;
  else if (sel == 1) r = INT_MIN / -1;
  else if (sel == 2) r = INT_MIN % -1;
  else if (sel == 3) r = 1 << 31;
  else if (sel == 4) r = -INT_MIN;
  else r = -1 << 1;
  return r;
}
