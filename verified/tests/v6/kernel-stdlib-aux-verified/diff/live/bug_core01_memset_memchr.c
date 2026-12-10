#include <string.h>

int f_memset_bug(void) {
  char buf[4] = {0, 0, 0, 0};
  memset(buf, 0xFF, 4);
  int x = buf[0];
  /*@ check bug_false_proved: \false; */
  return x;
}

void f_memchr_bug(void) {
  char buf[4] = {(char)0xFF, 0, 0, 0};
  void *p = memchr(buf, 0xFF, 4);
  /*@ assert bug_memchr_null: p == \null; */
  (void)p;
}
