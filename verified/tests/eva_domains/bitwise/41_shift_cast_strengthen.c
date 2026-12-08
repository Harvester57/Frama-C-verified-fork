/* Issue #41: reduced product omits strengthen_v after Shiftlt/Shiftrt and cast.
 * s1 has fixed byte 0x55 at bits [8..15]; s2 = s1 >> 8 puts 0x55 in low byte;
 * s3 = (unsigned char)s2 is concretely 0x55.
 * Native bitwise leaves s3 == 0x55 Unknown; verified-bitwise proves Valid. */
#include <__fc_builtin.h>

int main(void) {
  unsigned nd = Frama_C_unsigned_int_interval(0u, 0xFFFFFFFFu);
  unsigned s1 = (nd & 0x00FF00FFu) | 0xAA005500u;
  unsigned s2 = s1 >> 8;
  unsigned char s3 = (unsigned char)s2;
  /*@ assert s3 == 0x55; */
  return (int)s3;
}
