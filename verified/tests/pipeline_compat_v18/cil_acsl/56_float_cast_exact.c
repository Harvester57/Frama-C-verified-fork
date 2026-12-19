/* Reproducer for #56 (pub/frama-c#2832, !71): Cil.isExactFloat fails to check
 * single-precision rounding exactness before dropping (float) cast.
 * 1.000000059604644775390625 (= 1 + 2^-24) is exact in double but rounds to
 * 1.0f in single precision. On stock Frama-C, (float) is dropped, so
 * (float)1.000000059604644775390625 == 1.000000059604644775390625 is proved Valid. */
void f(void) {
  /*@ assert bad_float_drop: (float)1.000000059604644775390625 == 1.000000059604644775390625; */
}
