#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1; int x,y;
int main(void){ int *p = v ? &x : &y;
  //@ assert A: !\separated(p,&y);
#ifndef __FRAMAC__
  printf("p==&y: %d\n", p==&y);
#endif
  return 0;}
