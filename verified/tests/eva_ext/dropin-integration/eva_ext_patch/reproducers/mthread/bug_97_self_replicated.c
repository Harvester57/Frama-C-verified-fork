#include <mthread.h>
int g = 0;
void *worker(void *arg) {
  int id = (int)(long)arg;
  if (id == 1) {
    g = 42;
  } else {
    int r = g;
    /*@ assert r == 0; */
  }
  return 0;
}
int main(void) {
  for (int i = 1; i <= 2; i++) {
    int t = Frama_C_thread_create((void *)0, worker, (void *)(long)i);
    Frama_C_thread_start(t);
  }
  return 0;
}
