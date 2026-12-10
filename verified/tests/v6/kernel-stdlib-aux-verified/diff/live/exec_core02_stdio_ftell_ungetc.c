#include <errno.h>
#include <stdio.h>

int main(void) {
  FILE *fp = tmpfile();
  if (!fp) return 1;
  errno = 0;
  long pos = ftell(fp);
  int pos_err = errno;
  int u = ungetc(0x141, fp);
  fclose(fp);
  if (pos >= 0 && pos_err == 0 && u == 0x41) {
    printf("EXEC_OK KSA_LIBC_CORE_02\n");
    return 0;
  }
  return 1;
}
