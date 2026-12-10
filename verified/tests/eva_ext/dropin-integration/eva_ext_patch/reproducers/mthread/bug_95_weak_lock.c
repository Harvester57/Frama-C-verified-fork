#include <mthread.h>
volatile int cond;
int g = 0;
int m1, m2;
void *worker(void *arg) {
  (void)arg;
  Frama_C_mutex_lock(m1);
  g = 42;
  Frama_C_mutex_unlock(m1);
  return 0;
}
int main(void) {
  m1 = Frama_C_mutex_init("m1");
  m2 = Frama_C_mutex_init("m2");
  int t = Frama_C_thread_create("w", worker, (void *)0);
  Frama_C_thread_start(t);
  int m = cond ? m1 : m2;
  Frama_C_mutex_lock(m);
  g = 0;
  int r = g;
  /*@ assert r == 0; */
  Frama_C_mutex_unlock(m);
  return r;
}
