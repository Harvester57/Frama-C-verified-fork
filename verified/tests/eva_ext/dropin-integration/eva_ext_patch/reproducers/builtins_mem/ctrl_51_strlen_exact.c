#include <string.h>
size_t res;
int main(void) {
  char s[5] = "abcd";
  res = strlen(s);
  /*@ assert res == 4; */
  return (int)res;
}
