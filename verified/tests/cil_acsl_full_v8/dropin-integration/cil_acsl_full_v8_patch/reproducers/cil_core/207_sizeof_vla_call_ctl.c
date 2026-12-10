/* Control for #207: VLA size computed before sizeof and constant array sizeof. */
#include "../show.h"
int calls;
int f(void) { calls++; return 3; }
int main(void)
{
  int n = f();
  unsigned long s = sizeof(int[n]);
  unsigned long t = sizeof(int[10]);
  SHOW(s, s);
  SHOW(t, t);
  SHOW(calls, calls);
  return 0;
}
