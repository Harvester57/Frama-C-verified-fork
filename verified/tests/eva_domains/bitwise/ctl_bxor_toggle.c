/* Control: bitwise XOR + AND cancels known bits across two masks.
 * cvalue alone leaves res == 0x00FF0000u Unknown; bitwise domains prove Valid. */
#include <__fc_builtin.h>

int main(void) {
  unsigned nd = Frama_C_unsigned_int_interval(0u, 0xFFFFFFFFu);
  unsigned a = (nd & 0xFF00FFFFu) | 0x00AA0000u;
  unsigned b = a ^ 0x00550000u;
  unsigned res = b & 0x00FF0000u;
  /*@ assert res == 0x00FF0000u; */
  return (int)res;
}
