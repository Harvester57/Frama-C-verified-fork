#include <stdio.h>
/*@ requires -200 <= x <= -129;
    ensures \result < -128; */
signed char f(int x) { return (signed char)x; }
#ifdef RUN
int main(void){ signed char r = f(-129); printf("f(-129)=%d post(<-128)=%d\n", r, r < -128); return 0; }
#endif