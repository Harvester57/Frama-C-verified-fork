#include <stdio.h>

int main(void) {
  const unsigned char hex_b[2] = {(unsigned char)'\x0b', (unsigned char)'\x1b'};
  const unsigned char dec_as_oct[2] = {(unsigned char)'\011', (unsigned char)'\027'};
  const unsigned char ctl_b[2] = {(unsigned char)'\x07', (unsigned char)'\x09'};
  if (hex_b[0] == 11 && hex_b[1] == 27 &&
      dec_as_oct[0] == 9 && dec_as_oct[1] == 23 &&
      ctl_b[0] == 7 && ctl_b[1] == 9) {
    printf("EXEC_OK KSA_PRINT_04\n");
    return 0;
  }
  return 1;
}
