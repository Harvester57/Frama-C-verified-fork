/* Control for #440: exact power-of-two integer to float32 conversion. */
#include <stdint.h>

int ok = 0;

int main(void) {
  int64_t x = 16777216LL; /* 2^24, exact in float32 */
  float f = (float)x;
  if (f == 16777216.0f) {
    ok = 1;
  }
  return ok;
}
