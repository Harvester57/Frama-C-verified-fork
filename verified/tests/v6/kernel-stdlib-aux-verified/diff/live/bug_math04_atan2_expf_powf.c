#include <errno.h>
#include <math.h>

int main(void) {
  errno = 0;
  double r1 = atan2(0x1p-1074, 2.0);
  /*@ assert bug_atan2_errno_zero: errno == 0; */
  errno = 0;
  float r2 = expf(-0x1.9fe368p6f);
  /*@ assert bug_expf_errno_zero: errno == 0; */
  return (r1 == 0.0 && r2 > 0.0f) ? 0 : 1;
}
