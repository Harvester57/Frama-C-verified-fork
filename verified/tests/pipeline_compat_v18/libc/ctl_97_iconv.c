/* Issue #97 passing control: iconv shift-state reset (NULL buffers) checked with WP. */
#include <iconv.h>
#include <stddef.h>

/*@ ensures \true; */
int test_iconv_reset_wp(iconv_t cd) {
  size_t r = iconv(cd, NULL, NULL, NULL, NULL);
  int c = iconv_close(cd);
  return (r == (size_t)-1 || c == -1) ? 1 : 0;
}
