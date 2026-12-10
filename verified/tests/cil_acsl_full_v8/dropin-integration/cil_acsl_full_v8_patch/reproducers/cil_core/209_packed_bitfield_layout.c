/* Issue #209: packed struct zero-width and byte-spanning bit-field layout.
   gcc and clang: sz1=5, ob1=4, sz2=9, ob2=8, sz3=5, byte1=0, c3=3. */
#include <stddef.h>
#include <string.h>
#include "../show.h"
struct __attribute__((packed)) P1 { char a; int : 0; char b; };
struct __attribute__((packed)) P2 { char a : 3; long long : 0; char b; };
struct __attribute__((packed)) P3 { unsigned char a : 7; unsigned b : 31; unsigned char c : 2; };
struct P1 g1;
struct P3 g3;
int main(void)
{
  unsigned char top;
  g1.b = 7;
  g3.c = 3;
  memcpy(&top, (unsigned char *)&g3 + 4, 1);
  SHOW(sz1, sizeof(struct P1));
  SHOW(ob1, offsetof(struct P1, b));
  SHOW(sz2, sizeof(struct P2));
  SHOW(ob2, offsetof(struct P2, b));
  SHOW(sz3, sizeof(struct P3));
  SHOW(byte1, ((unsigned char *)&g1)[1]);
  SHOW(c3, top >> 6);
  return 0;
}
