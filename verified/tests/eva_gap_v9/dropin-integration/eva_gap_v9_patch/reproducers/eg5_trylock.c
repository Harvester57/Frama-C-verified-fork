#include <pthread.h>
#include <errno.h>

pthread_mutex_t m;
int hit_ebusy = 0;

void *worker(void *arg) {
  (void)arg;
  pthread_mutex_lock(&m);
  pthread_mutex_unlock(&m);
  return 0;
}

int main(void) {
  pthread_t t;
  pthread_mutex_init(&m, 0);
  pthread_create(&t, 0, worker, 0);
  int r = pthread_mutex_trylock(&m);
  if (r == EBUSY) {
    hit_ebusy = 1;
  } else if (r == 0) {
    pthread_mutex_unlock(&m);
  }
  /*@ check hit_ebusy == 0; */
  return 0;
}
