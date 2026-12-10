#ifndef __FRAMAC__
#include <stdio.h>
#endif
int x,y;
int main(void){int *a=&x,*b=&y;
  unsigned char *d=(unsigned char*)&b; unsigned char *s=(unsigned char*)&a;
  d[0]=s[0]; d[1]=s[1]; d[2]=s[2]; d[3]=s[3]; d[4]=s[4]; d[5]=s[5]; d[6]=s[6]; d[7]=s[7];
  x=1; *b=2;
  //@ assert A: x==1;
#ifndef __FRAMAC__
  printf("x=%d\n",x);
#endif
  return 0;}
