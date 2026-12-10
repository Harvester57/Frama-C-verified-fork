#include <inttypes.h>
#include <stdio.h>

int main(void) {
  imaxdiv_t d0 = imaxdiv(0, -1);
  imaxdiv_t d1 = imaxdiv(7, -2);
  if (d0.quot == 0 && d0.rem == 0 && d1.quot == -3 && d1.rem == 1) {
    printf("EXEC_OK KSA_LIBC_CORE_08\n");
    return 0;
  }
  return 1;
}
