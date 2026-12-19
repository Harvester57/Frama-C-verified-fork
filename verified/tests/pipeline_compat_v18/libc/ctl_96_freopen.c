/* Issue #96 passing control: standard fopen/getc/fclose without freopen/fdopen. */
#include <stdio.h>

int main(void) {
  FILE *f = fopen("/dev/null", "r");
  if (!f) return 1;
  int c = getc(f);
  fclose(f);
  return c;
}
