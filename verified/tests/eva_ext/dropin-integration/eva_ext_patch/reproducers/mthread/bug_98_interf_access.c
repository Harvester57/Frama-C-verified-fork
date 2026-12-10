#include <mthread.h>
volatile int cond;
int g1 = 0;
int g2 = 0;
void *w1(void *arg) {
  (void)arg;
  int *p = cond ? &g1 : &g2;
  *p = 1;
  return 0;
}
void *w2(void *arg) {
  (void)arg;
  int a = g1;
  if (a == 1) {
    g2 = 0;
    int b = g2;
    /*@ assert b == 0; */
  }
  return 0;
}
int main(void) {
  int t1 = Frama_C_thread_create("w1", w1, (void *)0);
  int t2 = Frama_C_thread_create("w2", w2, (void *)0);
  Frama_C_thread_start(t1);
  Frama_C_thread_start(t2);
  return 0;
}
