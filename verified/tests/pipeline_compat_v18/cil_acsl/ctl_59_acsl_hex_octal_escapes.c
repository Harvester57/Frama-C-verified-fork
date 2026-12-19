/* Passing control for #59: valid 2-digit ACSL hex/octal escapes and
 * single ASCII wide-character constant. */
void f(void) {
  /*@ assert ok_hex_41: '\x41' == 65; */
  /*@ assert ok_oct_101: '\101' == 65; */
  /*@ assert ok_wide_A: L'A' == 65; */
}
