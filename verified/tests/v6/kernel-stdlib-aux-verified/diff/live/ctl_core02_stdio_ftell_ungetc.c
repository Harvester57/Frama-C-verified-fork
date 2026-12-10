#include <errno.h>
#include <stdio.h>

int main(void) {
  FILE *fp = tmpfile();
  if (!fp) return 0;
  int u = ungetc(0x41, fp);
  if (u != EOF) {
    /*@ assert ctl_ungetc_ascii: u == 0x41; */
  }
  fclose(fp);
  return 0;
}
