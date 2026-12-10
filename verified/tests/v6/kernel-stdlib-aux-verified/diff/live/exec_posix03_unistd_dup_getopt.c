#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <unistd.h>

int main(void) {
  int pfd[2];
  if (pipe(pfd) != 0) return 1;
  int low = pfd[0];
  int high = pfd[1];
  close(low);
  int d = dup(high);
  int ok = (d >= 0 && d < high);
  if (d >= 0) close(d);
  close(high);
  if (ok) {
    printf("EXEC_OK KSA_POSIX_03\n");
    return 0;
  }
  return 1;
}
