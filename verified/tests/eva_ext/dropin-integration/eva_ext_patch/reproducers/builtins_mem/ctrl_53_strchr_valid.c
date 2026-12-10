#include <string.h>
int main(void) {
  char buf[4] = "xyz";
  char *p = strchr(buf, 'z');
  /*@ assert p == &buf[2]; */
  return p != 0;
}
