struct S { int a[2][3]; };
/*@ requires \valid(p); requires p->a[1][1] == 7; ensures \result == 7; */
int f(struct S *p) { struct S s = *p; return s.a[1][1]; }
