/* Issue #102 passing control: mutating a separated wide char does not touch fmt,
 * and swprintf into a 4-wchar_t buffer with literal L"ab" satisfies preconditions.
 */
#include <wchar.h>

/*@
  requires \valid(other);
  requires \valid_read(fmt + (0 .. 7));
  requires \separated(fmt + (0 ..), other);
*/
void mutate_other_wide(wchar_t *fmt, wchar_t *other) {
  *other = L'x';
  /*@ check wfmt_unchanged_other: wformat_length(fmt) == \at(wformat_length(fmt), Pre); */
}

/*@ requires \valid(buf + (0 .. 3)); */
int swprintf_safe(wchar_t *buf) {
  return swprintf(buf, 4, L"ab");
}
