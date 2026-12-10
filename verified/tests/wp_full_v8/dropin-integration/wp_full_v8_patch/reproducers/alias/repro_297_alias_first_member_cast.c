#ifndef __FRAMAC__
#include <stdio.h>
#endif
struct I{int *g;}; struct O{struct I in;} o; int x;
int main(void){ struct I *pi=(struct I*)&o; pi->g=&x; int *r=o.in.g;
#ifndef __FRAMAC__
 printf("%d\n",r==&x);
#endif
 return r==&x; }
