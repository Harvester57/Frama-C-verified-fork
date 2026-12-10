#include <string.h>

/*@ requires \valid(dst + (0 .. 7));
    requires \valid_read(src + (0 .. 3)) && \initialized(src + (0 .. 3));
    requires \forall integer i; 0 <= i ==> src[i] != '\0';
    requires \separated(dst + (0 .. 7), src + (0 .. 3));
*/
void test_stpncpy_bug(char *dst, const char *src) {
  char *p = stpncpy(dst, src, 4);
  /*@ assert bug_stpncpy_false: \false; */
  (void)p;
}
