#include <pthread.h>

int global_val = 42;

void *worker(void *arg) {
  (void)arg;
  return &global_val;
}

int main(void) {
  pthread_t t;
  void *ret = 0;
  pthread_create(&t, 0, worker, 0);
  if (pthread_join(t, &ret) == 0) {
    int v = *(int *)ret;
    /*@ check v == 42; */
    return v;
  }
  return 0;
}
