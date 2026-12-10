#define _POSIX_C_SOURCE 200809L
#include <sys/stat.h>

int main(void) {
  int rc = futimens(0, (const struct timespec *)0);
  /*@ assert ctl_msgrcv_ret: rc == 0 || rc == -1; */
  return rc == 0 ? 0 : 1;
}
