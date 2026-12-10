/* Control for #205: brace list first, element designator after it. */
#include "../show.h"
struct I { int a; int b[3]; };
struct P { int x; int y; };
struct Q { struct P p; int z; };
struct I g1 = { .b = { 7 }, .b[1] = 5 };
struct Q g2 = { .p = { 1 }, .p.y = 4 };
int main(void)
{
  struct I l1 = { .b = { 7 }, .b[1] = 5 };
  SHOW(g1b1, g1.b[1]);
  SHOW(g2py, g2.p.y);
  SHOW(l1b1, l1.b[1]);
  SHOW(g1b0, g1.b[0]);
  return 0;
}
