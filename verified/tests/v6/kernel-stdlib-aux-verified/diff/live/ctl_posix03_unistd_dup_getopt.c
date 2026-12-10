#include <unistd.h>

int main(void) {
  int pfd[2];
  if (pipe(pfd) != 0) return 0;
  int d = dup(pfd[0]);
  /*@ assert ctl_dup_nonneg: d == -1 || d >= 0; */
  if (d >= 0) close(d);
  close(pfd[0]);
  close(pfd[1]);
  return 0;
}
