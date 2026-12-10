#include <stddef.h>
#ifndef __FRAMAC__
#include <stdio.h>
#endif

int g;

/*@ nullable_args p;
  @ requires \valid(q);
  @ requires *q == 0;
  @ assigns g;
  @ ensures *q == 0;
  @*/
void f_nullable_bug(int *p, int *q) {
  if (p != NULL) {
    int tmp = *p;
    (void)tmp;
  }
  g = 1;
}

/*@ ensures A: g == 0; */
int main(void) {
  g = 0;
  f_nullable_bug(NULL, &g);
#ifndef __FRAMAC__
  printf("g=%d\n", g);
  return 0;
#else
  return g;
#endif
}
