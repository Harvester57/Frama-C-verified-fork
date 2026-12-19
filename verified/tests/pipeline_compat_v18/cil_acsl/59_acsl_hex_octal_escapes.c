/* Reproducer for #59: ACSL hex/octal escapes and wide-character truncation.
 * On stock Frama-C:
 * - '\x041' is misparsed as multi-char 1025 instead of 65 ('A'),
 * - L'\xffffffff' is not truncated to wchar_t (-1 on LP64 signed int). */
void f(void) {
  /*@ assert bad_hex_041: '\x041' == 1025; */
  /*@ assert bad_wchar_ffffffff: L'\xffffffff' == 4294967295; */
}
