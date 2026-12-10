#ifndef __FRAMAC__
#include <stdio.h>
#endif

int x;
int *gp;

/*@ assigns gp \from \nothing; */
void init(void) {
  gp = &x;
}

/*@ assigns *gp \from \nothing; */
void set(void) {
  *gp = 2;
}

int main(void) {
  init();
  x = 1;
  set();
  //@ assert A: x == 1;
#ifndef __FRAMAC__
  printf("x=%d\n", x);
#endif
  return 0;
}
