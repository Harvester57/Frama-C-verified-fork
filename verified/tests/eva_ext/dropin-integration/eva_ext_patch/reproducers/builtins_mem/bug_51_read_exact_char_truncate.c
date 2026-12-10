/* BMEM-03 / GitHub issue #51 (Soundness):
 * builtins_string.ml:66-68 (read_exact_char)
 * backward_comp_left Rle offset (Z.max (the_max_int from) (pos_min_int offset))
 * truncates matching offsets strictly above max(from) in periodic offsetmaps.
 * With default -eva -eva-builtins-auto (i in [0..10]), strchr drops &a[3]
 * (concrete i = 9 -> first NUL at byte 12 = (char*)&a[3]).
 * With -eva-ilevel 2 (i in [8..11]), strlen and strnlen collapse to {0}
 * while concrete i = 9 has length 3 and pointer &a[3].
 */
#include <string.h>
#include <__fc_builtin.h>

size_t res_strlen;
size_t res_strnlen;
char *res_strchr;
void *res_memchr;

int main(void) {
  int a[5] = {0x01020300, 0x01020300, 0x01020300, 0x01020300, 0x01020300};
  size_t i = Frama_C_size_t_interval(8, 11);
  res_strlen = strlen((char *)a + i);
  res_strnlen = strnlen((char *)a + i, 10);
  res_strchr = strchr((char *)a + i, 0);
  res_memchr = memchr((char *)a + i, 0, 10);
  return (int)res_strlen;
}
