/* Issue #202: Typed_float.parse_hexadecimal double-rounds single-precision hex
 * float literals through binary64. 0x1.0000010000000000000001p0f rounds to
 * 0x1.000002p0f (> 1.0f), not 1.0f. */
int main(void) {
  float a = 0x1.0000010000000000000001p0f;
  int gt = (a > 1.0f);
  /*@ assert gt == 1; */
  return gt;
}
