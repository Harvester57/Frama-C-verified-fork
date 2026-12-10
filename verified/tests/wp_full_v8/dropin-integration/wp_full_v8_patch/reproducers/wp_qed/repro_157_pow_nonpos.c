/* Reproducer: wp/Cmath.ml builtin_pow rewrites pow(a, 0) -> 1 and pow(a, 1) -> a
 * without requiring a > 0 (where ACSL \pow is defined). */
/*@ lemma bad_pow_nonpos: \pow(0.0, 0.0) == 1.0 && \pow(-1.0, 1.0) == -1.0; */
