/* Issue #44 passing control: non-buggy string.h strcat with \old pre-state
   length and separated buffers (passes both WP and Eva on stock and v18). */
#include <string.h>

/*@ requires valid_string(d) && \valid(d + (0 .. 15)) && valid_read_string(s);
    requires strlen(d) + strlen(s) < 16;
    requires \separated(d + (0 .. 15), s + (0 .. strlen(s)));
    assigns d[0 .. 15];
    ensures pre_state_length: strlen(d) == \old(strlen(d) + strlen(s));
*/
void append_right(char *d, const char *s) {
  strcat(d, s);
}

int main(void) {
  char d[8] = "ab";
  char *p = strcat(d, "cd");
  /*@ check appended: p == &d[0] && d[4] == 0; */
  return p == d && d[4] == 0 ? 0 : 1;
}
