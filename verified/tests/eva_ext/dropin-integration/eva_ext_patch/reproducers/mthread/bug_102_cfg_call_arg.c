#include <mthread.h>
int g = 0;
int m1;
void *worker(void *arg) {
  (void)arg;
  Frama_C_mutex_lock(m1);
  g = 42;
  Frama_C_mutex_unlock(m1);
  return 0;
}
int take_and_lock(int x) {
  Frama_C_mutex_lock(m1);
  return x;
}
int main(void) {
  m1 = Frama_C_mutex_init("m1");
  int t = Frama_C_thread_create("w", worker, (void *)0);
  Frama_C_thread_start(t);
  int r = take_and_lock(g);
  Frama_C_mutex_unlock(m1);
  return r;
}
