/* Regression test for verified_bitwise.ml Shiftlt wrapping (musl/sqrt.c:50 &
 * mbedtls/aes.c:436): CVal.forward_binop returns the unwrapped left-shift
 * x * 2^s; modular wrapping happens in rewrap_integer. Both native bitwise
 * and verified-bitwise must preserve reachability (no false Bottom /
 * NON TERMINATING FUNCTION) and prove exact wrapped values. */
#include <stdint.h>
#include <__fc_builtin.h>

static uint32_t rotl8_u32(uint32_t x) {
  return ((x << 8) & 0xFFFFFFFFu) | (x >> 24);
}

int main(void) {
  /* Case A (musl/sqrt.c:50): uint64_t shift whose min(ix) * 2^11 >= 2^64. */
  union { double f; uint64_t i; } u;
  u.f = Frama_C_double_interval(0.25, 4.0);
  uint64_t ix = u.i;
  uint64_t m = (ix << 11) | 0x8000000000000000ULL;
  int top_nibble = (int)(m >> 60);
  /*@ assert top_nibble >= 8 && top_nibble <= 15; */
  /*@ check top_nibble == 8; */

  /* Case B (mbedtls/aes.c:436): uint32_t left-shift by 8 exceeding 2^32. */
  uint32_t ft = Frama_C_unsigned_int_interval(0x10000000u, 0x10FFFFFFu);
  uint32_t r32 = rotl8_u32(ft);
  /*@ assert (r32 & 0xFFu) == 0x10u; */
  /*@ check r32 == 0x00000010u; */

  /* Case C: concrete uint32_t left-shift wrap yields exact constant. */
  uint32_t c32 = 0x12345678u;
  uint32_t w32 = c32 << 8;
  /*@ assert w32 == 0x34567800u; */
  /*@ check w32 == 0u; */

  return top_nibble + (int)(r32 & 0xFFu) + (int)(w32 >> 24);
}
