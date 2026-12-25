/* Genuine C99 workload exercising offsm_domain.ml:store_via_bw (BitwiseOffsm_core):
     - api_bw_store
     - om_create_isotropic
     - pt_add
     - pt_find

   Two variables (keep1, keep2) hold multi-interval bitwise offsetmaps in the
   bitwise (offsm) domain's Memory.Map. Zero-size empty-struct writes (e1 = e2
   and ext_empty(&e1)) enter offsm_domain.ml:246 -> store_via_bw on two distinct
   non-empty Memory.Map states (before and after killing keep2). The return
   value ((keep1 >> 8) & 0xffU) evaluates to {0} strictly because keep1's
   bitwise offsetmap survives store_via_bw (om_create_isotropic -> pt_add ->
   api_bw_store -> pt_find).

   Target CLI:
     frama-c -no-unicode -machdep gcc_x86_64 -eva -eva-domains cvalue,bitwise \
       -eva-msg-key d-bitwise offsm_bw_store.c
*/

volatile unsigned int nondet;

struct empty {};

/*@ assigns *e \from \nothing; */
extern void ext_empty(struct empty *e);

/*@ assigns p[0 ..] \from \nothing; */
extern void ext_kill_var(char *p);

int main(void) {
  unsigned int keep1 = nondet & 0xffff00ffU;
  unsigned int keep2 = nondet & 0xff00ffffU;
  struct empty e1, e2;

  /* First 0-size write: Memory.Map contains {keep1, keep2}. */
  e1 = e2;
  ext_empty(&e1);

  /* Kill keep2, then repeat 0-size write on distinct Memory.Map {keep1}. */
  ext_kill_var((char *)&keep2);
  e1 = e2;
  ext_empty(&e1);

  Frama_C_dump_each();
  unsigned int mid_byte = (keep1 >> 8) & 0xffU;
  return (int)mid_byte;
}
