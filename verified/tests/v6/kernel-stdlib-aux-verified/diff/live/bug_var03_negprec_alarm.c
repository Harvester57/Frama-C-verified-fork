#include <stdio.h>

/* Missing-UB-alarm reproducer (C99 7.19.6.1p5: negative precision argument to
   %.*s is ignored, so %s still requires a valid NUL-terminated string).
   Frama-C evaluates valid_read_nstring(s, -1) vacuously true and emits 0 alarms
   for both NULL and a non-NUL-terminated char buffer. */
int main(void) {
  char non_nul[2] = {'a', 'b'};
  printf("%.*s", -1, (char *)0);
  printf("%.*s", -1, non_nul);
  return 0;
}
