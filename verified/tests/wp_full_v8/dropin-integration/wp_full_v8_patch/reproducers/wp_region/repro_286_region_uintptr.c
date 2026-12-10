#ifndef __FRAMAC__
#include <stdio.h>
#endif
#include <stdint.h>
int x;
int main(void){ uintptr_t a=(uintptr_t)&x; int *q=(int*)a; x=1; *q=2;
  //@ assert A: x==1;
#ifndef __FRAMAC__
  printf("x=%d\n",x);
#endif
  return 0;}
