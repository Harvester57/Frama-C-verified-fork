#ifndef __FRAMAC__
#include <stdio.h>
#endif
struct S{int *f;}; int x;
int main(void){ struct S s1; s1.f=&x; struct S s2 = s1; int *r=s2.f;
#ifndef __FRAMAC__
 printf("%d\n",r==&x);
#endif
 return r==&x; }
