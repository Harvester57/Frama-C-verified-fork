#include <mthread.h>
volatile int cond;
int g = 0;
void *w1(void *arg) { (void)arg; g = 42; return 0; }
void *w2(void *arg) { (void)arg; return 0; }
int main(void) {
  int t1 = Frama_C_thread_create("w1", w1, (void *)0);
  int t2 = Frama_C_thread_create("w2", w2, (void *)0);
  int t = cond ? t1 : t2;
  Frama_C_thread_start(t);
  int r = g;
  /*@ assert r == 0; */
  return r;
}
