#ifndef __FRAMAC__
#include <stdio.h>
#endif
struct S{int a;int b;} s;
int main(void){ int *q=&s.a; *q=1; s.a=2;
  //@ assert A: *q==1;
#ifndef __FRAMAC__
  printf("*q=%d\n",*q);
#endif
  return 0;}
