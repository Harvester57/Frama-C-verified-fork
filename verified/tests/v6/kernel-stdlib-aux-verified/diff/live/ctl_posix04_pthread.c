#include <pthread.h>

int main(void) {
  pthread_mutex_t m;
  int r = pthread_mutex_init(&m, 0);
  /*@ assert ctl_mutex_init_ok: r >= 0; */
  return r == 0 ? 0 : 1;
}
