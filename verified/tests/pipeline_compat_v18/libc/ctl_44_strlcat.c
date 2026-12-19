/* Issue #44 passing control: strlcat with \old pre-state length and separated buffers. */
#include <string.h>

/*@ requires valid_string(d) && \valid(d + (0 .. 15)) && valid_read_string(s);
    requires strlen(d) + strlen(s) < 16;
    requires \separated(d + (0 .. 16), s + (0 .. strlen(s)));
    assigns d[0 .. 15];
    ensures pre_state_length: \result == \old(strlen(d) + strlen(s));
*/
size_t append_right(char *d, const char *s) {
  return strlcat(d, s, 16);
}

int main(void) {
  char d[8] = "ab";
  size_t r = strlcat(d, "cd", sizeof d);
  /*@ check appended: r == 4; */
  return r == 4 ? 0 : 1;
}
