#include <math.h>

int test_sqrtf_2(void) {
  float r = sqrtf(2.0f);
  if (r == 0x1.6a09e6p+0f) {
    /*@ assert bug_sqrtf2_false: \false; */
    return 1;
  }
  return 0;
}
