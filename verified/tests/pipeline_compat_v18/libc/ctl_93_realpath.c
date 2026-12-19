/* Issue #93 passing control: null_file_name behavior (returns NULL, sets EINVAL). */
#include <errno.h>
#include <limits.h>
#include <stdlib.h>

int main(void) {
  char buf[PATH_MAX];
  errno = 0;
  char *r = realpath(NULL, buf);
  /*@ check null_res: r == \null; */
  /*@ check einval_set: errno == EINVAL; */
  return (r == NULL && errno == EINVAL) ? 0 : 1;
}
