/* Reproducer: wp/MemLoader.ml unconditional Array_get contradicts Array_framed
 * on OOB index s.a[2], deriving \false. */
struct S { int a[2]; };
/*@ requires \valid(p) && \valid(&p->a[2]);
    ensures \false;
*/
void f(struct S *p) {
    struct S s1 = *p;
    int *q = &p->a[2];
    *q = p->a[2] + 1;
    struct S s2 = *p;
    /*@ assert s1.a[2] == p->a[2] - 1; */
    /*@ assert s2.a[2] == p->a[2]; */
    /*@ assert s1 == s2; */
}
