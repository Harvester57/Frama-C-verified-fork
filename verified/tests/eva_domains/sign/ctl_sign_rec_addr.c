/* Control for verified-sign: recursion with an address-taken local. Eva
   renames such a local at each recursive call (Eval.recursion.substitution)
   and hands finalize_call the reverted record; the adapter must give the
   core's sm_finalize_recursive_call the start-call direction, or the copy
   bases stay in the state and a later call drops it to top (collision).
   Concretely: depth(4) returns 5 and every x is positive. */
static int depth(int n)
{
  int x = n + 1;
  int *p = &x;
  if (n > 0) depth(n - 1);
  *p = *p + 0;
  /*@ assert x > 0; */
  return x;
}

int main(void)
{
  int a = depth(4);
  int b = depth(3);
  /*@ assert a > 0 && b > 0; */
  return a + b == 9 ? 0 : 1;
}
