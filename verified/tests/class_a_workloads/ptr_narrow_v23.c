/* Genuine C99 workload exercising Model_core_rocq.pmv_narrow_v2 via
   Eva transfer_specification.ml:approximate_narrow_states_list ->
   Cvalue.Model.narrow -> V_Offsetmap.narrow_reinterpret ->
   V_Or_Uninitialized.narrow -> MC_v.narrow_mc.

   Verified empirically: invokes Model_core_rocq.pmv_narrow_v2 4 times
   with exit code 0 and 0 alarms.
*/

int a = 1, b = 2, c = 3, d = 4;
int *p;
volatile int nd;

/*@
  assigns \nothing;
  behavior b1:
    assumes x > 0;
    ensures p == &a || p == &b;
  behavior b2:
    assumes x <= 0;
    ensures p == &b || p == &c;
  behavior b3:
    assumes x < 0;
    ensures p == &a || p == &d;
  behavior b4:
    assumes x >= 0;
    ensures p == &b || p == &d;
  complete behaviors b1, b2;
  complete behaviors b3, b4;
*/
extern void refine_p(int x);

int main(void) {
  p = nd ? &a : (nd ? &b : (nd ? &c : &d));
  refine_p(nd);
  return p ? *p : 0;
}
