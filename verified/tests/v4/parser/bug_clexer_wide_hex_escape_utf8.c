#include <stddef.h>
int main(void) {
  const wchar_t *ws = L"é";
  int len = (int)(sizeof(L"é") / sizeof(wchar_t));
  int c0 = (int)ws[0];
  int wc = (int)L'é';
  /*@ assert wrong_len: len == 3; */
  /*@ assert wrong_c0: c0 == 195; */
  /*@ assert wrong_wc: wc == 169; */
  return (len == 2 && c0 == 0xe9 && wc == 0xe9) ? 0 : 1;
}
