/* Issue #240: Cil.fitsInInt IBool accepts 0..255, so numeric_coerce erases
 * (_Bool)2 as a no-op cast and WP proves false (_Bool)2 == 2 Valid. */
void f(void) {
  /*@ assert A: (_Bool)2 == 2; */
}
