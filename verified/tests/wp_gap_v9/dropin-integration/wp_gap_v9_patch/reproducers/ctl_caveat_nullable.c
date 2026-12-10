#include <stddef.h>

int g;

/*@ requires \valid(p);
  @ requires \valid(q);
  @ requires *q == 0;
  @ assigns g;
  @ ensures *q == 0;
  @*/
void f_nullable_ctl(int *p, int *q) {
  if (p != NULL) {
    int tmp = *p;
    (void)tmp;
  }
  g = 1;
}

/*@ ensures A: g == 0; */
int main(void) {
  int dummy = 0;
  g = 0;
  f_nullable_ctl(&dummy, &g);
  return g;
}
