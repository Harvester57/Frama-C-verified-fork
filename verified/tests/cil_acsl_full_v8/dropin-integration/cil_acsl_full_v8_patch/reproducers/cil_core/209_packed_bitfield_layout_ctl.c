/* Control for #209: unpacked zero-width bit-fields and non-spanning packed bit-fields. */
#include <stddef.h>
#include <string.h>
#include "../show.h"
struct P1 { char a; int : 0; char b; };
struct P2 { char a : 3; long long : 0; char b; };
struct __attribute__((packed)) P3 { char a; int b; char c; };
struct __attribute__((packed)) P4 { unsigned char a : 3; unsigned b : 5; unsigned char c : 2; };
struct P4 g4;
int main(void)
{
  unsigned char top;
  g4.c = 3;
  memcpy(&top, (unsigned char *)&g4 + 1, 1);
  SHOW(sz1, sizeof(struct P1));
  SHOW(ob1, offsetof(struct P1, b));
  SHOW(sz2, sizeof(struct P2));
  SHOW(ob2, offsetof(struct P2, b));
  SHOW(sz3, sizeof(struct P3));
  SHOW(ob3, offsetof(struct P3, b));
  SHOW(sz4, sizeof(struct P4));
  SHOW(c4, top & 3);
  return 0;
}
