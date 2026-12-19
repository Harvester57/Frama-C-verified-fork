/* Issue #44 reproducer: strlcat contract in share/libc/string.h.
 * 1) WP unsoundly proves post_state_length (`\result == strlen(d) + strlen(s)`
 *    evaluated in the post-state) before the fix; after the fix it is Unproved.
 * 2) Eva marks no_nul_within_n and zero_size invalid before the fix.
 * 3) Eva fails to catch overlapping src[n..strlen(src)] in overlap_call.
 */
#include <string.h>

/*@ requires valid_string(d) && \valid(d + (0 .. 15)) && valid_read_string(s);
    requires strlen(d) + strlen(s) < 16;
    requires \separated(d + (0 .. 16), s + (0 .. strlen(s)));
    assigns d[0 .. 16];
    ensures post_state_length: \result == strlen(d) + strlen(s);
*/
size_t append_wrong(char *d, const char *s) {
  return strlcat(d, s, 16);
}

struct s_guard {
  char d[4];
  char next;
};

int main(void) {
  char f[8] = "abcdef";
  size_t rf = strlcat(f, "x", 3);
  /*@ check no_nul_within_n: rf == 4; */

  size_t r0 = strlcat(f, "xy", 0);
  /*@ check zero_size: r0 == 2; */

  struct s_guard v = {"a", 'Z'};
  strlcat(v.d, "b", sizeof v.d);
  /*@ check next_kept: v.next == 'Z'; */

  char ov[32] = "0123456789abcdefghij";
  strlcat(ov + 16, ov, 8);
  return 0;
}
