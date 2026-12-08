/* Issue #29: Abstract_offset.add_index omits inner array bounds check.
 * p = (unsigned char *)&m; p[5] writes m[1][1] = 7 (C11 6.3.2.3p7).
 * Native multidim marks r == 7 Dead/Invalid; verified-multidim stays sound. */
int main(void) {
  unsigned char m[2][4] = {{0}};
  unsigned char *p = (unsigned char *)&m;
  p[5] = 7;
  unsigned char r = m[1][1];
  /*@ assert r == 7; */
  return (int)r;
}
