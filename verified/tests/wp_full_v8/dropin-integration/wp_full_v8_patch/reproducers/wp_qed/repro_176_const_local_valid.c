/* Reproducer: wp/MemVar.ml valid_base omits const check on local variables,
 * contradicting MemTyped negative base and proving BOTH \valid(&x) and !\valid(p) for p == &x. */
void f(void) {
    const int x = 1;
    const int *p = &x;
    /*@ check \valid(&x); */
    /*@ check !\valid(p); */
}
