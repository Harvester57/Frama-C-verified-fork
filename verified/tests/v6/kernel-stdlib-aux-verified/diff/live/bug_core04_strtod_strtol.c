#include <errno.h>
#include <stdlib.h>

int main(void) {
  char *end = NULL;
  errno = 0;
  double v = strtod("1e500", &end);
  /*@ assert bug_strtod_errno_zero: errno == 0; */
  (void)v;
  return 0;
}
