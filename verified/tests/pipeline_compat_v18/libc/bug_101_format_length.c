/* Issue #101 reproducer: format_length{L}(char *format) in share/libc/stdio.h
 * lacks a reads clause, so WP treats it as reads nothing and unsoundly proves
 * format_length invariance and overflowing snprintf preconditions after mutating fmt.
 */
#include <stdio.h>

/*@ requires \valid(fmt); */
void mutate_format(char *fmt) {
  fmt[0] = 'x';
  /*@ check unchanged: format_length(fmt) == \at(format_length(fmt), Pre); */
}

void snprintf_after_mutate(void) {
  char buf[4];
  char fmt[16] = "ab";
  snprintf(buf, 16, fmt);
  fmt[0] = 'a';
  fmt[1] = 'b';
  fmt[2] = 'c';
  fmt[3] = 'd';
  fmt[4] = 'e';
  fmt[5] = '\0';
  snprintf(buf, 16, fmt);
}
