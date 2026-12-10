#ifndef __FRAMAC__
#include <stdio.h>
#endif
union U{int *p; int *q;}; int x;
int main(void){ union U u; u.p=&x; int *r=u.q;
#ifndef __FRAMAC__
 printf("%d\n",r==&x);
#endif
 return r==&x; }
