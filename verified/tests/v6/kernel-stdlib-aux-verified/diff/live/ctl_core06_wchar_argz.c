#include <wchar.h>

int main(void) {
  wchar_t dst[8] = {0};
  wchar_t *r = wcscpy(dst, L"abc");
  /*@ assert ctl_wcscpy_ok: r == &dst[0]; */
  return r == &dst[0] ? 0 : 1;
}
