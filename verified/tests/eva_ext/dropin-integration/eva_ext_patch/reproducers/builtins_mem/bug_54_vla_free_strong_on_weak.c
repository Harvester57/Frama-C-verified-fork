/* BMEM-06 / GitHub issue #54 (Soundness):
 * builtins_malloc.ml:665 (frama_c_vla_free)
 * Unconditionally calls free_aux state ~strong:true bases_to_remove, ignoring
 * _card_to_remove / Base.is_weak. Under -eva-alloc-builtin imprecise, helper's
 * VLA exit strongly frees shared weak __alloc_w_main, turning main's live VLA
 * into ESCAPINGADDR with a false invalid dangling_pointer alarm and dead code.
 */
#include <__fc_builtin.h>

int outer_val = 0;

int helper(int n) {
  int v[n];
  v[0] = 99;
  return v[0];
}

int main(void) {
  int n = Frama_C_interval(2, 4);
  int v[n];
  v[0] = 42;
  int h = helper(n);
  outer_val = v[0] + h;
  return outer_val;
}
