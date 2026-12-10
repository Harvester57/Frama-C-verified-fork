#include <sys/msg.h>

struct mymsg {
  long mtype;
  char mtext[16];
};

int main(void) {
  struct mymsg r;
  r.mtype = 0;
  r.mtext[0] = 'A';
  ssize_t n = msgrcv(0, &r, 4, 0, 0);
  /*@ assert bug_msgrcv_unchanged: r.mtext[0] == 'A'; */
  return (int)n;
}
