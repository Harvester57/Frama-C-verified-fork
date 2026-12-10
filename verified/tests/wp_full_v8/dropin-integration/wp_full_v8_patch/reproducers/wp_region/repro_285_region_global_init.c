#ifndef __FRAMAC__
#include <stdio.h>
#endif
int x; int *g=&x;
int main(void){ x=0; *g=1;
  //@ assert A: x==0;
#ifndef __FRAMAC__
  printf("x=%d\n",x);
#endif
  return 0;}
