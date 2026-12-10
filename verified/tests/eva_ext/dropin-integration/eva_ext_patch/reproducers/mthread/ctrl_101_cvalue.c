#include <mthread.h>
volatile int cond;
int g1 = 0, g2 = 0;
int m1;
void *worker(void *arg) {
  (void)arg;
  Frama_C_mutex_lock(m1);
  g1 = 42;
  g2 = 42;
  Frama_C_mutex_unlock(m1);
  return 0;
}
int main(void) {
  m1 = Frama_C_mutex_init("m1");
  int t = Frama_C_thread_create("w", worker, (void *)0);
  Frama_C_thread_start(t);
  int *p = cond ? &g1 : &g2;
  Frama_C_mutex_lock(m1);
  *p = 0;
  Frama_C_mutex_unlock(m1);
  int r = *p;
  /*@ assert r == 0; */
  return r;
}
