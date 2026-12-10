#ifndef __FRAMAC__
#include <stdio.h>
#endif
int x,y;
/*@ assigns ((char*)d)[0..n-1] \from ((char*)s)[0..n-1]; */
void mycpy(void *d, const void *s, unsigned long n){
  unsigned char *dd=d; const unsigned char *ss=s; for(unsigned long i=0;i<n;i++) dd[i]=ss[i]; }
int main(void){int *a=&x,*b=&y; mycpy(&b,&a,sizeof b); x=1; *b=2;
  //@ assert A: x==1;
#ifndef __FRAMAC__
  printf("x=%d\n",x);
#endif
  return 0;}
