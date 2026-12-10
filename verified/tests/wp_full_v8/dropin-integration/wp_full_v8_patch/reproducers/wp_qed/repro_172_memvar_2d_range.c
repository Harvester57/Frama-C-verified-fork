/* Reproducer: wp/MemVar.ml range_check passes outer dim 3 into inner check,
 * proving OOB \valid(a[2] + (0..11)) on int a[3][4]. */
int a[3][4];
/*@ ensures \valid(a[2] + (0..11)); */
void f(void) {
    a[0][0] = 0;
}
