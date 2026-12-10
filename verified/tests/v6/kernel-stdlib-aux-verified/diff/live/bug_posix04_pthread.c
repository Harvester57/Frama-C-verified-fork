#include <pthread.h>

static int g_inited = 0;
static void init_fn(void) { g_inited = 1; }

int main(void) {
  pthread_mutexattr_t ma;
  pthread_mutex_t m;
  pthread_cond_t c;
  pthread_mutexattr_init(&ma);
  pthread_mutexattr_settype(&ma, PTHREAD_MUTEX_ERRORCHECK);
  pthread_mutex_init(&m, &ma);
  pthread_cond_init(&c, 0);
  int r = pthread_cond_wait(&c, &m);
  /*@ assert bug_cond_wait_zero: r == 0; */
  pthread_once_t once = PTHREAD_ONCE_INIT;
  pthread_once(&once, init_fn);
  /*@ assert bug_once_unchanged: g_inited == 0; */
  return r;
}
