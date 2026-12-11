/* Reproducer: wp/CodeSemantics.ml emits ill-typed Why3 comparison for float in if(x),
 * causing Why3 Error: Type mismatch between ieee_float.Float32.t and int.
 * (\is_finite(x) is required so x cannot be -inf with (real)x == 0.0 under #441.) */
/*@ requires \is_finite(x) && x == 0.0f && \sign(x) == \Negative;
    ensures \result == 0;
*/
int f(float x) {
    if (x) return 1;
    return 0;
}
