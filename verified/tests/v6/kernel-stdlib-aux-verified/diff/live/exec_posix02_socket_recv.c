#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <sys/socket.h>
#include <unistd.h>

int main(void) {
  int sv[2];
  if (socketpair(AF_UNIX, SOCK_DGRAM, 0, sv) != 0) return 1;
  const char *msg = "0123456789abcdefghij";
  (void)send(sv[0], msg, 20, 0);
  char buf[4];
  ssize_t n = recv(sv[1], buf, sizeof buf, MSG_TRUNC);
  close(sv[0]);
  close(sv[1]);
  if (n == 20) {
    printf("EXEC_OK KSA_POSIX_02\n");
    return 0;
  }
  return 1;
}
