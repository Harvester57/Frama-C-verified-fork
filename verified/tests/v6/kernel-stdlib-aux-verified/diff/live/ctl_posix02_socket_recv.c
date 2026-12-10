#define _POSIX_C_SOURCE 200809L
#include <sys/socket.h>

int main(void) {
  int sv[2];
  if (socketpair(AF_UNIX, SOCK_DGRAM, 0, sv) != 0) return 0;
  char buf[4];
  ssize_t n = recv(sv[1], buf, sizeof buf, 0);
  /*@ assert ctl_recv_normal: n == -1 || (0 <= n && n <= 4); */
  return (n == -1 || (0 <= n && n <= 4)) ? 0 : 1;
}
