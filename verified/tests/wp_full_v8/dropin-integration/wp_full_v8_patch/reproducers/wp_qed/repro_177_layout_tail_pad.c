/* Reproducer: default Typed Layout.fits ignores tail padding of struct Inner,
 * proving o1.c == 4 after writing ((struct O2 *)&o1)->c = 4 (actual o1.c == 7). */
struct Inner { int a; char b; };
struct O1 { struct Inner in1; char c; };
struct O2 { int a; char b; char c; };
/*@ ensures \result == 4; */
char f(void) {
    struct O1 o1;
    o1.in1.a = 1;
    o1.in1.b = 2;
    o1.c = 7;
    ((struct O2 *)&o1)->c = 4;
    return o1.c;
}
