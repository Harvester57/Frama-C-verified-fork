#include <stdio.h>

int main(void) {
  char buf1[8] = "ZZZZZZZ";
  char buf2[8] = "ZZZZZZZ";
  char buf3[8] = "ZZZZZZZ";
  int r1 = sscanf("hello", "%[a-z]", buf1);
  int r2 = sscanf("hello", "%4c", buf2);
  int r3 = sscanf("hello", "%c", buf3);
  if (r1 == 1 && buf1[0] == 'h' && buf1[1] == 'e' && buf1[5] == '\0' &&
      r2 == 1 && buf2[0] == 'h' && buf2[1] == 'e' && buf2[3] == 'l' &&
      r3 == 1 && buf3[0] == 'h' && buf3[1] == 'Z') {
    printf("EXEC_OK KSA_VAR_01\n");
    return 0;
  }
  return 1;
}
