/* Issue #101 passing control: mutating a separated buffer preserves format_length(fmt)
 * when reads format[0..strlen(format)] is declared, and snprintf into a 16-byte buffer
 * with "ab" satisfies buffer preconditions.
 */
#include <stdio.h>

/*@
  requires valid_read_string(fmt);
  requires \valid(other);
  requires \separated(fmt + (0 .. strlen(fmt)), other);
*/
void mutate_other(char *fmt, char *other) {
  *other = 'x';
  /*@ check unchanged_other: format_length(fmt) == \at(format_length(fmt), Pre); */
}

int snprintf_safe(void) {
  char buf[16];
  return snprintf(buf, sizeof(buf), "ab");
}
