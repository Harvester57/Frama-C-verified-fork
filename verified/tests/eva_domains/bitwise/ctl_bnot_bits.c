/* Control: bitwise NOT inverts known byte, then AND masks it.
 * cvalue alone leaves res == 0x00A50000u Unknown; bitwise domains prove Valid. */
#include <__fc_builtin.h>

int main(void) {
  unsigned nd = Frama_C_unsigned_int_interval(0u, 0xFFFFFFFFu);
  unsigned a = (nd & 0xFF00FFFFu) | 0x005A0000u;
  unsigned b = ~a;
  unsigned res = b & 0x00FF0000u;
  /*@ assert res == 0x00A50000u; */
  return (int)res;
}
