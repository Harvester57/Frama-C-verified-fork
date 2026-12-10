/*@ requires \valid(p); ensures \initialized(p); */
void f(int *p) { *p = 1; }
