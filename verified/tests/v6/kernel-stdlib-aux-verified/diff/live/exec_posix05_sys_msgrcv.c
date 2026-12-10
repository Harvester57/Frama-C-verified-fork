#define _XOPEN_SOURCE 700
#include <stdio.h>
#include <string.h>
#include <sys/ipc.h>
#include <sys/msg.h>

struct mymsg {
  long mtype;
  char mtext[16];
};

int main(void) {
  int qid = msgget(IPC_PRIVATE, IPC_CREAT | 0600);
  if (qid < 0) return 1;
  struct mymsg s;
  s.mtype = 7;
  memcpy(s.mtext, "XYZW", 4);
  if (msgsnd(qid, &s, 4, 0) != 0) {
    msgctl(qid, IPC_RMID, NULL);
    return 1;
  }
  struct mymsg r;
  memset(&r, 'A', sizeof r);
  ssize_t n = msgrcv(qid, &r, 4, 0, 0);
  msgctl(qid, IPC_RMID, NULL);
  if (n == 4 && r.mtype == 7 && r.mtext[0] == 'X') {
    printf("EXEC_OK KSA_POSIX_05\n");
    return 0;
  }
  return 1;
}
