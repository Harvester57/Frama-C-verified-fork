/* Control for verified-sign under recursion (start/finalize of recursive
   calls go through the core's sm_start_recursive_call and
   sm_finalize_recursive_call). Concretely: fact(5) = 120, and the local
   k of each frame stays positive across the inner call. */
static int fact(int n)
{
  int k = n;
  if (n <= 1) return 1;
  int r = fact(n - 1);
  /*@ assert k > 0; */
  return k * r;
}

int main(void)
{
  int r = fact(5);
  /*@ assert r > 0; */
  return r == 120 ? 0 : 1;
}
