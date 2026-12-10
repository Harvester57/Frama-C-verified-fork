/* Issue #207: C99 6.5.3.4p2 sizeof of VLA containing a call evaluates once. */
#include "../show.h"
int calls;
int f(void) { calls++; return 3; }
int main(void)
{
  unsigned long s = sizeof(int[f()]);
  SHOW(s, s);
  SHOW(calls, calls);
  return 0;
}
