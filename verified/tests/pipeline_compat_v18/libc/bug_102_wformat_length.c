/* Issue #102 reproducer: wformat_length{L}(wchar_t *format) in share/libc/wchar.h
 * lacks a reads clause, causing WP to treat it as invariant across writes to fmt
 * and unsoundly prove overflowing swprintf preconditions.
 */
#include <wchar.h>

/*@
  requires \valid(buf + (0 .. 3));
  requires \valid(fmt + (0 .. 7));
  requires \separated(buf + (0 .. 3), fmt + (0 .. 7));
  requires \valid(buf + (0 .. wformat_length(fmt) - 1));
*/
int f(wchar_t *buf, wchar_t *fmt) {
  fmt[0] = L'a';
  fmt[1] = L'b';
  fmt[2] = L'c';
  fmt[3] = L'd';
  fmt[4] = L'e';
  fmt[5] = L'f';
  fmt[6] = L'g';
  fmt[7] = L'\0';
  /*@ check fmt_unchanged: wformat_length(fmt) == \at(wformat_length(fmt), Pre); */
  return swprintf(buf, 8, fmt);
}
