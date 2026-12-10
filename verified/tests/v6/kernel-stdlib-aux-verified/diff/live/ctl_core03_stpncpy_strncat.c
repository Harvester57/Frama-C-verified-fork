#define _POSIX_C_SOURCE 200809L
#include <string.h>

/*@ requires \valid(dst + (0 .. 7));
    requires valid_read_string(src);
    requires strlen(src) < 4;
    requires \separated(dst + (0 .. 7), src + (0 .. 3));
*/
void test_stpncpy_ctl(char *dst, const char *src) {
  char *p = stpncpy(dst, src, 4);
  /*@ check ctl_false_unproved: \false; */
  (void)p;
}
