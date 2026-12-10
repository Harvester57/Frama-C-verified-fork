#include <mthread.h>
void *worker(void *arg) {
  int *p = (int *)arg;
  *p = 42;
  return 0;
}
int main(void) {
  int local_x = 0;
  int t = Frama_C_thread_create("w", worker, &local_x);
  Frama_C_thread_start(t);
  int r = local_x;
  /*@ assert r == 0; */
  return r;
}
