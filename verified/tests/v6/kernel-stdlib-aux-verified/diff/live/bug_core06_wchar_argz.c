#include <wchar.h>

int main(void) {
  wchar_t dst[8] = {L'Z', L'Z', L'Z', L'Z', 0};
  const wchar_t *src = L"abc";
  size_t n = wcsxfrm(dst, src, 8);
  /*@ assert bug_wcsxfrm_unchanged: dst[1] == L'Z'; */
  (void)n;
  return 0;
}
