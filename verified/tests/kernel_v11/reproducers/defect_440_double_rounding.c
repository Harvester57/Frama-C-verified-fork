/* Defect #440: double-rounding in 64-bit integer to float32 conversion.
   9007200865353727 = 2^53 + 2^29 + 2^28 + ... rounds in IEEE-754 single
   precision to 9007200328482816.0f (0x1.000002p+53), whereas double-rounding
   via binary64 produces 9007201402224640.0f (0x1.000004p+53). */
#include <stdint.h>

volatile int64_t nondet;
int hit_exact = 0;
int hit_double_rounded = 0;

int main(void) {
  int64_t x = 9007200865353727LL;
  float f = (float)x;
  /* Exact binary32 result is 9007200328482816.0f */
  if (f == 9007200328482816.0f) {
    hit_exact = 1;
  } else {
    hit_double_rounded = 1;
  }
  return hit_exact;
}
