#include <mthread.h>
int g = 0;
void *worker(void *arg) {
  (void)arg;
  g = 2;
  return 0;
}
int main(void) {
  int t = Frama_C_thread_create("w", worker, (void *)0);
  Frama_C_thread_start(t);
  g = 1;
  /*@ assert g == 1; */
  return 0;
}
