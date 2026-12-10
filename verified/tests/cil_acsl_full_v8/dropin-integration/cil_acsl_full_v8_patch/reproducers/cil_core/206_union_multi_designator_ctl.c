/* Control for #206: single designator per union initializer. */
#include "../show.h"
union U { int i; char c; };
union U g = { .c = 9 };
int main(void)
{
  union U u = { .i = 0x01020304 };
  SHOW(u, u.i);
  SHOW(gc, g.c);
  return 0;
}
