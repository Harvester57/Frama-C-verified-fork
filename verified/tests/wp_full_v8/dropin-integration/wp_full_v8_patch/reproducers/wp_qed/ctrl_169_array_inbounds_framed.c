struct S { int a[2]; };
/*@ requires \valid(p); ensures \result == p->a[1]; */
int f(struct S *p) { struct S s = *p; return s.a[1]; }
