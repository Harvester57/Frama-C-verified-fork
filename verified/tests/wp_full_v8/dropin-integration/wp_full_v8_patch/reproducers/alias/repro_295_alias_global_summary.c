#ifndef __FRAMAC__
#include <stdio.h>
#endif
int g; int *get(void){ return &g; }
int main(void){ int *p=get(); int *q=&g;
#ifndef __FRAMAC__
 printf("%d\n",p==q);
#endif
 return p==q; }
