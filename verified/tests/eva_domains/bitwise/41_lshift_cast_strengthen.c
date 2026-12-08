/* Issue #41 (second witness): left shift + truncating cast strengthening.
 * s1 has fixed byte 0x5A at bits [8..15]; s2 = s1 << 8 moves it to bits [16..23];
 * s3 = s2 >> 16 puts 0x5A in low byte; s4 = (unsigned char)s3 is concretely 0x5A.
 * Native bitwise leaves s4 == 0x5A Unknown; verified-bitwise proves Valid. */
#include <__fc_builtin.h>

int main(void) {
  unsigned nd = Frama_C_unsigned_int_interval(0u, 0xFFFFFFFFu);
  unsigned s1 = (nd & 0xFFFF00FFu) | 0x00005A00u;
  unsigned s2 = s1 << 8;
  unsigned s3 = s2 >> 16;
  unsigned char s4 = (unsigned char)s3;
  /*@ assert s4 == 0x5A; */
  return (int)s4;
}
