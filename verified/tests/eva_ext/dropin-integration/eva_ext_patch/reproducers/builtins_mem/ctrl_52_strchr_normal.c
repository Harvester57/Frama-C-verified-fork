#include <string.h>
char *res;
int main(void) {
  char s[4] = "abc";
  res = strchr(s, 'b');
  /*@ assert res == &s[1]; */
  return res != 0;
}
