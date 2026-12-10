/*@ ensures \result == 2; */
int f(void) { int x = 1; *(int *)&x = 2; return x; }
