#include <ctype.h>
#include <strings.h>
#ifdef __FRAMAC__
#include <string.c>
#include <ctype.c>
#endif

int main(void) {
  int c = strcasecmp("a", "b");
  int b = isblank('\n');
  /*@ assert bug_strcasecmp_inverted: c > 0; */
  /*@ assert bug_isblank_nl: b != 0; */
  return c + b;
}
