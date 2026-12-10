/* BMEM-01 / GitHub issue #49 (Soundness):
 * builtins_memory.ml:290-296 (frama_c_memset_imprecise)
 * Missing Model.is_reachable guard on add_binding ~exact:false for the
 * optional tail [size_min .. size_max - 1]. When n = 2 (valid C99!),
 * memset(b, 0, 2) succeeds, reached = 1 is reachable. Frama-C 34.0~beta
 * with -eva -eva-builtins-auto collapses post-memset to Bottom / dead code.
 */
#include <string.h>
#include <__fc_builtin.h>

int reached = 0;

int main(void) {
  char b[2] = {1, 2};
  size_t n = Frama_C_size_t_interval(2, 4);
  memset(b, 0, n);
  reached = 1;
  return b[0] + reached;
}
