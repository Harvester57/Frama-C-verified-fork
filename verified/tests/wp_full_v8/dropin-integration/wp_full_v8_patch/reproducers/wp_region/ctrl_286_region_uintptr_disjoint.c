#include <stdint.h>
int x, y;
int main(void){ uintptr_t a=(uintptr_t)&y; int *q=(int*)a; x=1; *q=2;
  //@ assert A: x==1;
  return 0;}
