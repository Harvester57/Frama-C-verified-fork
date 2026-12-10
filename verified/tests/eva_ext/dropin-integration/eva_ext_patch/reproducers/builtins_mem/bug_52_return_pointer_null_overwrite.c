/* BMEM-04 / GitHub issue #52 (Soundness):
 * builtins_string.ml:298 (return_pointer)
 * Cvalue.V.add Base.null Ival.zero cvalue strongly overwrites Base.null
 * instead of joining NULL into cvalue. On -absolute-valid-range 0x100-0x2ff,
 * when p[0] in {'a','b'} and p[1] == '\0', strchr/memchr/wcschr/wmemchr
 * erase 0x100 and unsoundly return {0} (NULL only) with 0 alarms.
 */
#include <string.h>
#include <stdint.h>
#include <__fc_builtin.h>

char *res_strchr;
void *res_memchr;

int main(void) {
  char *p = (char *)(uintptr_t)0x100;
  p[0] = (char)Frama_C_interval('a', 'b');
  p[1] = '\0';
  res_strchr = strchr(p, 'a');
  res_memchr = memchr(p, 'a', 2);
  return res_strchr != 0;
}
