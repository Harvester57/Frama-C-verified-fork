/* BMEM-08 / GitHub issue #56 (Crash + Soundness):
 * builtins_malloc.ml:502-503 (zero_to_max_bytes)
 * Uses Bit_utils.max_byte_size () (SIZE_MAX + 1 = 2^bits) instead of SIZE_MAX.
 * On x86_64 default, calloc(SIZE_MAX/2 + 1, 2) crashes with Cil.Not_representable.
 * On x86_32 with -eva-no-alloc-returns-null, it misses the overflow, returns
 * non-NULL (is_null == 0) with 0 warnings, and for reallocarray frees old block.
 */
#include <stdlib.h>
#include <stdint.h>

void *p;
int is_null = -1;

int main(void) {
  p = calloc(SIZE_MAX / 2 + 1, 2);
  is_null = (p == 0);
  return is_null;
}
