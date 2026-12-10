#include <stdio.h>
#include <wchar.h>

int main(void) {
  wchar_t dst[16] = {L'Z', L'Z', L'Z', L'Z', 0};
  size_t n = wcsxfrm(dst, L"abc", 16);
  if (n > 0 && dst[1] != L'Z') {
    printf("EXEC_OK KSA_LIBC_CORE_06\n");
    return 0;
  }
  return 1;
}
