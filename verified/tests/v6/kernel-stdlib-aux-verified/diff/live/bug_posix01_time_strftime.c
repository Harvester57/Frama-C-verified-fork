#include <time.h>

int main(void) {
  struct tm t = {0};
  t.tm_mday = 1;
  char buf[8] = {0};
  size_t n = strftime(buf, 0, "%Y", &t);
  /*@ assert bug_strftime_false: \false; */
  return (int)n;
}
