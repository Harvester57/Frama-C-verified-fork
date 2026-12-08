/* Control: bitwise OR + AND extracts known byte from mixed unknown word.
 * cvalue alone leaves (x & 0x00FF0000u) == 0x005A0000u Unknown;
 * bitwise and verified-bitwise both prove Valid. */
#include <__fc_builtin.h>

int main(void) {
  unsigned nd = Frama_C_unsigned_int_interval(0u, 0xFFFFFFFFu);
  unsigned x = (nd & 0xFF00FFFFu) | 0x005A0000u;
  unsigned m = x & 0x00FF0000u;
  /*@ assert m == 0x005A0000u; */
  return (int)m;
}
