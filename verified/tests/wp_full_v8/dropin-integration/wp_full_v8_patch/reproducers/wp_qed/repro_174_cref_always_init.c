/* Reproducer: Typed+ref assumes CREF pointee is always initialized,
 * proving \false from requires !\initialized(p). */
/*@ requires \valid(p) && !\initialized(p);
    ensures \false;
*/
void f(int *p) {
    *p = 1;
}
