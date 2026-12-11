/* Paired C99 Eva test for #443: strictly out-of-bounds memcpy paste.
   Eva must emit an alarm and reach bottom (non-terminating). */
#include <string.h>

int main(void) {
  int src = 99;
  int dst = 7;
  int *oob = &dst + 2;
  memcpy(oob, &src, sizeof(int));
  return dst;
}
