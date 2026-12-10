/* Control for #208: logical negation as right operand of && / || in ICE. */
#include "../show.h"
enum { E = 0 || !1 };
int g = 1 && !0;
int a[0 || !0];
int main(void)
{
  int c = 0;
  switch (g) {
  case 1 && !0: c = 1; break;
  default: break;
  }
  SHOW(e, E);
  SHOW(g, g);
  SHOW(n, sizeof a / sizeof a[0]);
  SHOW(c, c);
  return 0;
}
