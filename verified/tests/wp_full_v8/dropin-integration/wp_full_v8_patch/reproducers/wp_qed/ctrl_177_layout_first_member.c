struct Inner { int a; char b; };
struct O1 { struct Inner in1; char c; };
/*@ ensures \result == 5; */
int f(void) { struct O1 o1; o1.in1.a = 1; *(int *)&o1 = 5; return o1.in1.a; }
