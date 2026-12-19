/* Reproducer for #59 (octal escape out of range): '\400' (256 > 255)
 * crashes stock Frama-C with Invalid_argument("Char.chr") instead of
 * reporting a clean range error. */
void f(void) {
  /*@ assert bad_oct_400: '\400' == 0; */
}
