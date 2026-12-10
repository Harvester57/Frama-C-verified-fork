/* Reproducer: default Typed Layout.fits conflates int** and char**,
 * proving x == 1 after **qq = 0 modifies x's low byte. */
/*@ ensures \result == 1; */
int f(void) {
    int x = 1;
    int *p = &x;
    char **qq = (char **)&p;
    **qq = 0;
    return x;
}
