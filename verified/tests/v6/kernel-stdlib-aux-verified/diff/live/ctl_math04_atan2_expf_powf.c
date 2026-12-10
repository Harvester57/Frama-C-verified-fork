#include <errno.h>
#include <math.h>

int main(void) {
  errno = 0;
  float b = expf(0.0f);
  /*@ assert ctl_math_normal: errno == 0 && \is_finite(b); */
  return (b == 1.0f) ? 0 : 1;
}
