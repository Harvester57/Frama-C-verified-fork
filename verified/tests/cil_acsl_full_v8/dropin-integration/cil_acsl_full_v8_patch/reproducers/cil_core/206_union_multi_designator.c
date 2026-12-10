/* Issue #206: valid C99 union initializer with two designators (last wins). */
#include "../show.h"
union U { int i; char c; };
union U g = { .i = 0x01020304, .c = 9 };
int main(void)
{
  union U u = { .c = 1, .i = 0x01020304 };
  SHOW(u, u.i);
  SHOW(gc, g.c);
  return 0;
}
