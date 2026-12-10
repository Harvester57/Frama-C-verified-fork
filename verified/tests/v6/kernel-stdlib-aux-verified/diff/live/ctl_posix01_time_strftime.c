#include <time.h>

int main(void) {
  struct tm t = {0};
  t.tm_year = 120;
  t.tm_mday = 1;
  char buf[8] = {0};
  size_t n = strftime(buf, sizeof buf, "%Y", &t);
  /*@ assert ctl_strftime_bounded: n < sizeof(buf); */
  return (int)n;
}
