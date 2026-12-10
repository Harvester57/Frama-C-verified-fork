#define _POSIX_C_SOURCE 200809L
#define _XOPEN_SOURCE 700
#include <errno.h>
#include <pthread.h>
#include <stdio.h>

static int g_inited = 0;
static void init_fn(void) { g_inited = 1; }

int main(void) {
  pthread_mutexattr_t ma;
  pthread_mutex_t m;
  pthread_cond_t c;
  pthread_mutexattr_init(&ma);
  pthread_mutexattr_settype(&ma, PTHREAD_MUTEX_ERRORCHECK);
  pthread_mutex_init(&m, &ma);
  pthread_cond_init(&c, NULL);
  int r = pthread_cond_wait(&c, &m);
  pthread_cond_destroy(&c);
  pthread_mutex_destroy(&m);
  pthread_mutexattr_destroy(&ma);
  pthread_once_t once = PTHREAD_ONCE_INIT;
  int ro = pthread_once(&once, init_fn);
  if (r == EPERM && ro == 0 && g_inited == 1) {
    printf("EXEC_OK KSA_POSIX_04\n");
    return 0;
  }
  return 1;
}
