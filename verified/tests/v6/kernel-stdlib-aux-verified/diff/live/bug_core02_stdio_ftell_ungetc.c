#include <errno.h>
#include <stdio.h>

int main(void) {
  FILE *fp = tmpfile();
  if (!fp) return 0;
  errno = 0;
  long pos = ftell(fp);
  /*@ assert bug_ftell_m1: pos == -1; */
  int u = ungetc(0x141, fp);
  if (u != EOF) {
    /*@ assert bug_ungetc_uncast: u == 0x141; */
  }
  fclose(fp);
  return (int)pos;
}
