#include <ctype.h>
#include <string.h>
#ifdef __FRAMAC__
#include <string.c>
#include <ctype.c>
#endif

int main(void) {
  int c = strcmp("a", "b");
  int b = isblank(' ');
  /*@ assert ctl_strcmp_order: c < 0 && b != 0; */
  return (c < 0 && b != 0) ? 0 : 1;
}
