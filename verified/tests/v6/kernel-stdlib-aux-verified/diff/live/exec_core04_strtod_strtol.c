#include <errno.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

int main(void) {
  char *end1 = NULL;
  errno = 0;
  double v = strtod("1e500", &end1);
  int ok1 = (isinf(v) && errno == ERANGE);
  const char *s = "abc";
  char *end2 = NULL;
  errno = 0;
  long lv = strtol(s, &end2, 10);
  int ok2 = (lv == 0 && end2 == s && errno == 0);
  if (ok1 && ok2) {
    printf("EXEC_OK KSA_LIBC_CORE_04\n");
    return 0;
  }
  return 1;
}
