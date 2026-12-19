/* Issue #93 reproducer: realpath behavior filesystem_error overlaps with
 * resolved_name_buffer, not_enough_memory, and allocate_resolved_name,
 * causing WP to prove \false and Eva to mark callers non-terminating.
 */
#include <errno.h>
#include <limits.h>
#include <stdlib.h>

/*@
  requires valid_read_string(path);
  requires \valid(buf + (0 .. PATH_MAX - 1));
*/
void with_buffer(const char *path, char *buf) {
  char *r = realpath(path, buf);
  (void)r;
  /*@ check unreachable_buf: \false; */
}

/*@
  requires valid_read_string(path);
  requires !is_allocable(PATH_MAX);
*/
void with_null_nomem(const char *path) {
  errno = 0;
  char *r = realpath(path, NULL);
  (void)r;
  /*@ check unreachable_nomem: \false; */
}

/*@ requires valid_read_string(path); */
void with_null_any(const char *path) {
  char *r = realpath(path, NULL);
  /*@ check always_null: r == \null; */
}

int main(void) {
  char buf[PATH_MAX];
  char *r = realpath("/bin/ls", buf);
  if (r != NULL) {
    /*@ check ok_ptr: r == &buf[0]; */
  }
  /*@ check unreachable_main: \false; */
  return 0;
}
