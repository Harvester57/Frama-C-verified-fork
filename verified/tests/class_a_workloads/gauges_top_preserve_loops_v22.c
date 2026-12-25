/* Genuine C99 workload exercising verified_gauges.ml:kill_ploc (Gauges_core):
     - api_gauges_top_preserve_loops

   Running verified-gauges with write_top_ro restricted to read-only mode (+r)
   and cvalue disabled evaluates *p = k inside write_top_ro through
   Domain_builder.Restrict.assign -> Verified_gauges.Domain.logic_assign ->
   kill_ploc on a Top-bases location (Addresses.Bits.Top(Base.SetLattice.Top)).
   Dropin_bridge.non_null_bijective_bids raises Abstract_interp.Error_Top,
   invoking Gauges_core_rocq.api_gauges_top_preserve_loops across multiple loop
   iterations (precise(0), multi([0..1],0), multi([0..2],0), multi([0..--],0)),
   clearing tracked variable values while preserving the loop stack.

   Target CLI:
     frama-c -no-unicode -eva -eva-domains=-cvalue,verified-gauges \
       -eva-domains-function verified-gauges:write_top_ro+r \
       -eva-msg-key d-verified-gauges gauges_top_preserve_loops.c
*/

volatile int nondet;

void write_top_ro(int *p, int k) {
  Frama_C_dump_each();
  *p = k;
  Frama_C_dump_each();
}

int main(void) {
  int *p = 0;
  int sum = 0;
  for (int i = 0; i < 6; i++) {
    sum += i;
    if (nondet) {
      write_top_ro(p, sum);
    }
  }
  return sum;
}
