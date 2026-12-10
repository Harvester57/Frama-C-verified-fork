#ifndef __FRAMAC__
#include <stdio.h>
#endif
/*@ assigns *p, *q; */
void f(int *p,int *q){ *p=1; *q=2;
  //@ assert A: *p==1;
#ifndef __FRAMAC__
  printf("*p=%d\n",*p);
#endif
}
/*@ assigns \nothing; */
void h(int *p,int *q){
  //@ assert B: \separated(p,q);
}
int x;
/*@ assigns x; */
int main(void){ h(&x,&x); f(&x,&x); return 0; }
