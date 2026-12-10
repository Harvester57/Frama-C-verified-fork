#include <stddef.h>
#ifndef __FRAMAC__
#include <stdio.h>
#endif

int x;
int a[2];

/*@ requires \pointer_comparable((void *)&x, (void *)0);
  @ ensures F: \false;
  @*/
void f_ptr_null(void) {}

/*@ ensures OOB: \pointer_comparable((void *)(&a[0] + 10), (void *)&a[0]);
  @*/
void f_ptr_oob(void) {}

#ifndef __FRAMAC__
int main(void) {
  printf("eq=%d\n", (void *)&x == (void *)0);
  return 0;
}
#endif
