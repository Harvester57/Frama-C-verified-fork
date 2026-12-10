#include <errno.h>
#include <stdlib.h>

int main(void) {
  char *end = NULL;
  errno = 0;
  long v = strtol("42", &end, 10);
  /*@ assert ctl_strtol_ok: \initialized(&v); */
  (void)v;
  return 0;
}
