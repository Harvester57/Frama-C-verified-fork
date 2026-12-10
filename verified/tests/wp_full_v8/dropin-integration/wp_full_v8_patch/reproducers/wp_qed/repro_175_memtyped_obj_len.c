/* Reproducer: wp/MemTyped.ml s_valid OBJ drops range length n,
 * proving \object_pointer(p + (0..1000)) from single-element \valid(p). */
/*@ requires \valid(p);
    ensures \object_pointer(p + (0..1000));
*/
void f(int *p) {
    *p = 1;
}
