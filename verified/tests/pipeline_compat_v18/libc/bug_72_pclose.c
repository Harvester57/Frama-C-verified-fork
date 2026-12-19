/* Issue #72 reproducer: is_open_pipe lacks a reads clause and pclose
 * assigns no ghost pipe state, so WP proves \false after pclose(p).
 */
#include <stdio.h>

int close_immediately(void) {
  FILE *p = popen("ls", "r");
  if (p == NULL)
    return -1;
  pclose(p);
  /*@ assert unreachable_false: \false; */
  return 0;
}
