/* Reproducer: wp/CodeSemantics.ml emits ill-typed Why3 comparison for float in if(x),
 * causing Why3 Error: Type mismatch between ieee_float.Float32.t and int. */
/*@ requires x == 0.0f && \sign(x) == \Negative;
    ensures \result == 0;
*/
int f(float x) {
    if (x) return 1;
    return 0;
}
