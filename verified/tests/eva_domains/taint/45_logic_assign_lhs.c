/* Issue #45, second witness (Taint_core): logic_assign ignores a tainted
   index in the assigned location.

   Concretely true: spec_arr(k) may change a[k] only (e.g. "a[k] = 7;").
   idx is 1 when secret != 0 and 2 otherwise, so whether a[1] is changed
   depends on secret: !\tainted(a[1]) is false.
   spec_b(2) changes b[2] only, with an untainted index:
   !\tainted(b[2]) is true.

   Native Eva: the \from clause is \nothing, so logic_assign never taints,
   whatever the index: !\tainted(a[1]) is proved Valid. */

volatile int v;
int secret, idx, a[4], b[4];

/*@ requires 0 <= k < 4;
    assigns a[k] \from \nothing; */
void spec_arr(int k);

/*@ requires 0 <= k < 4;
    assigns b[k] \from \nothing; */
void spec_b(int k);

int main(void) {
  secret = v;
  /*@ taint secret; */
  idx = secret ? 1 : 2;
  spec_b(2);
  spec_arr(idx);
  /*@ check defect: !\tainted(a[1]); */
  /*@ check control: !\tainted(b[2]); */
  return 0;
}
