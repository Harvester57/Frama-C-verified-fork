/* End-to-end CLI smoke/control for native -eva -eva-domains bitwise
   exercising patched offsm_value.ml (read_bit, merge_list slice splitting,
   ov_map2, sign_bit/signed_default casts) and offsm_domain.ml (D.store). */

#include <stdint.h>
#include <__fc_builtin.h>

int main(void) {
  /* Exercises merge_list slice splitting (0xff | [0..0xfffffffe]) */
  uint32_t x = Frama_C_unsigned_int_interval(0u, 0xfffffffeu);
  uint32_t r_or = 0xffu | x;
  uint32_t r_and = (x & 0x00ff00ffu) | 0x0000ff00u;
  uint32_t r_xor = 0x00aa0055u ^ 0x000f000fu;

  /* Exercises sign_bit / signed_default on signed extension casts */
  int8_t s_neg = (int8_t)-1;
  int8_t s_pos = (int8_t)66;
  int32_t ext_neg = (int32_t)s_neg;
  int32_t ext_pos = (int32_t)s_pos;

  Frama_C_show_each_bitwise_ctrl(r_or, r_and, r_xor, ext_neg, ext_pos);
  return 0;
}
