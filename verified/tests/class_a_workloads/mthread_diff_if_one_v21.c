#include <stddef.h>
#include <pthread.h>

volatile int nondet;
pthread_mutex_t m;
int shared = 0;

void *worker(void *arg) {
  pthread_mutex_lock(&m);
  shared += 1;
  pthread_mutex_unlock(&m);
  return arg;
}

int main(void) {
  pthread_t th;
  pthread_mutex_init(&m, NULL);
  if (nondet) {
    pthread_mutex_lock(&m);
  }
  /* m status is {1; 2} here; thread creation calls reset_mutexes -> Cvalue.V.diff_if_one */
  pthread_create(&th, NULL, worker, NULL);
  return shared;
}
