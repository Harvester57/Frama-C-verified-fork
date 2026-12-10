/* BMEM-02 / GitHub issue #50 (Crash):
 * builtins_memory.ml:584-585 (is_aligned_by)
 * Z.erem (Z.of_int (Base.alignof base)) alignment without alignment > 0 guard.
 * Frama-C 34.0~beta crashes with uncaught Division_by_zero (exit 125).
 */
#include <__fc_builtin.h>

int Frama_C_is_base_aligned(const void *p, size_t align);

int main(void) {
  int x = 1;
  return Frama_C_is_base_aligned(&x, 0);
}
