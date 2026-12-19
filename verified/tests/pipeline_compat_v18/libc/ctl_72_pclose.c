/* Issue #72 passing control: fread does not modify __fc_pipe_status, so
 * is_open_pipe(p) remains valid between popen and pclose.
 */
#include <stdio.h>

int read_then_close(void) {
  FILE *p = popen("ls", "r");
  if (p == NULL)
    return -1;
  char buf[16];
  fread(buf, 1, sizeof(buf), p);
  pclose(p);
  return 0;
}
