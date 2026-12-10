/* Issue #205: designated brace re-init stale subobject.
   C99 6.7.9p19 / gcc / clang: g1b1=0, g2py=0, g3=0, l1b1=0, g1b0=7. */
#include "../show.h"
struct I { int a; int b[3]; };
struct P { int x; int y; };
struct Q { struct P p; int z; };
struct I g1 = { .b[1] = 5, .b = { 7 } };
struct Q g2 = { .p.y = 4, .p = { 1 } };
int g3[2][2] = { [0][1] = 6, [0] = { 2 } };
int main(void)
{
  struct I l1 = { .b[1] = 5, .b = { 7 } };
  SHOW(g1b1, g1.b[1]);
  SHOW(g2py, g2.p.y);
  SHOW(g3, g3[0][1]);
  SHOW(l1b1, l1.b[1]);
  SHOW(g1b0, g1.b[0]);
  return 0;
}
