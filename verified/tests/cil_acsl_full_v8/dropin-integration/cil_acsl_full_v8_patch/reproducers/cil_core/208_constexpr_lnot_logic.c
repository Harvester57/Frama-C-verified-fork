/* Issue #208: C99 6.6p6 logical negation as left operand of && / || in ICE. */
#include "../show.h"
enum { E = !1 || 0 };
int g = !0 && 1;
int a[!0 || 0];
int main(void)
{
  int c = 0;
  switch (g) {
  case !0 && 1: c = 1; break;
  default: break;
  }
  SHOW(e, E);
  SHOW(g, g);
  SHOW(n, sizeof a / sizeof a[0]);
  SHOW(c, c);
  return 0;
}
