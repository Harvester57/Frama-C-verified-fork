#include <stddef.h>
int main(void) {
  const wchar_t *ws = L"e";
  int len = (int)(sizeof(L"e") / sizeof(wchar_t));
  int c0 = (int)ws[0];
  int wc = (int)L'e';
  /*@ assert ascii_len: len == 2; */
  /*@ assert ascii_c0: c0 == 101; */
  /*@ assert ascii_wc: wc == 101; */
  return 0;
}
