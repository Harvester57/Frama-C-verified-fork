/* Precision improvement (Octagons_core, bug_octagon_eval_ne_missing):
   Rewriting.evaluate_through_octagons omits Ne in native octagons.ml:520-529.

   Concretely: y = x + 1, so x != y is always 1.
   Native Eva (-eva-domains octagon): leaves ne in {0; 1} (Unknown).
   Verified drop-in (verified-octagon): evaluates Ne via Octagons_core
   (api_oct_eval_cmp RNe), proving check(ne == 1) Valid beyond cvalue. */
#include <__fc_builtin.h>
int main(void) {
  int x = Frama_C_interval(0, 10);
  int y = x + 1;
  int ne = (x != y);
  /*@ check ne == 1; */
  return ne;
}
