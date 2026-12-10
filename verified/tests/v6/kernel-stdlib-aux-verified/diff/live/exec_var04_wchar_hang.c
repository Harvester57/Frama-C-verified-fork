#include <stdio.h>
#include <wchar.h>

int main(void) {
  wchar_t out1[16];
  wchar_t out2[16];
  int r1 = swprintf(out1, 16, L"\x100");
  int r2 = swprintf(out2, 16, L"A");
  if (r1 == 1 && out1[0] == (wchar_t)0x100 && r2 == 1 && out2[0] == L'A') {
    printf("EXEC_OK KSA_VAR_04\n");
    return 0;
  }
  return 1;
}
