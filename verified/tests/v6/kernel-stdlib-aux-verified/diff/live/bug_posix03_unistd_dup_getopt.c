#include <unistd.h>

int main(void) {
  int pfd[2];
  if (pipe(pfd) != 0) return 0;
  int high = pfd[1];
  close(pfd[0]);
  int d = dup(high);
  /*@ assert bug_dup_ge_high: d == -1 || d >= high; */
  if (d >= 0) close(d);
  close(high);
  return 0;
}
