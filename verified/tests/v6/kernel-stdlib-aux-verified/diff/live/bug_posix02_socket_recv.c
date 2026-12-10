#include <sys/socket.h>

int main(void) {
  int sv[2];
  if (socketpair(AF_UNIX, SOCK_DGRAM, 0, sv) != 0) return 0;
  char buf[4];
  ssize_t n = recv(sv[1], buf, sizeof buf, MSG_TRUNC);
  /*@ assert bug_recv_trunc_le4: n == -1 || n <= 4; */
  return 0;
}
