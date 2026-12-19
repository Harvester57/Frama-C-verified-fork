/* Issue #97 reproducer: iconv.h has bare `assigns errno;` without \from,
 * omits `assigns \result` on iconv and iconv_close, mis-parenthesizes
 * `*outbuf[0 .. *outbytesleft-1]`, and fails to assign *inbuf/*inbytesleft/*outbuf/*outbytesleft.
 */
#include <iconv.h>
#include <stddef.h>

int main(void) {
  iconv_t cd = iconv_open("UTF-8", "ISO-8859-1");
  if (cd == (iconv_t)-1)
    return 1;
  char src[4] = "abc";
  char dst[8];
  char *in = src;
  char *out = dst;
  size_t inleft = 3;
  size_t outleft = sizeof(dst);
  size_t r = iconv(cd, &in, &inleft, &out, &outleft);
  size_t written = sizeof(dst) - outleft;
  int c = iconv_close(cd);
  return (r == (size_t)-1 || c == -1 || written == 0) ? 1 : 0;
}
