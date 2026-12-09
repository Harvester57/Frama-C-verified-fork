/* Regression test for verified_bitwise.ml Ival.zero float misclassification
 * (FreeRTOS/event_groups.c:637 & oscs_papabench): in Frama-C's Ival,
 * Ival.is_float Ival.zero is true. Integer 0 must not trigger the #38 float
 * guard in forward_unop BNot (which returned Top / {{ ANYTHING }}). */
#include <stdint.h>

int main(void) {
  uint32_t x = 5U;
  uint32_t mask = 0U;
  uint32_t inv_u = ~mask;
  /*@ assert inv_u == 0xFFFFFFFFU; */
  uint32_t r = x & inv_u;
  /*@ assert r == 5U; */

  int32_t sz = 0;
  int32_t inv_s = ~sz;
  /*@ assert inv_s == -1; */

  /* Shift-by-0 also exercises ival_to_core on Ival.zero. */
  uint32_t s0 = x << mask;
  /*@ assert s0 == 5U; */

  return (int)r + (int)inv_s + (int)s0;
}
