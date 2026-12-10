/* Reproducer: Typed+cast splits unsigned int and int into disjoint heaps,
 * proving x == 1 after *(unsigned int *)&x = 2 (C99 6.5p7 ground truth is x == 2). */
/*@ ensures \result == 1; */
int f(void) {
    int x = 1;
    *(unsigned int *)&x = 2;
    return x;
}
