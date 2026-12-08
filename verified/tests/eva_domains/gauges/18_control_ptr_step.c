/* Control for issue #18: pointer stepping inside a counted loop without
   narrowing integer casts.

   Concretely: p starts at u[0] and advances by 1 for 50 iterations, so at
   loop exit p == u + 50 (in particular &u[0] <= p <= &u[50]).

   cvalue alone widens p past the loop bound (leaving ok == 1 Unknown);
   both native gauges and verified-gauges prove ok == 1 Valid. */
int u[100];
int main(void) {
  int *p = u;
  for (int i = 0; i < 50; i++) {
    *p = i;
    p++;
  }
  int ok = (p == u + 50);
  /*@ assert ok == 1; */
  return ok;
}
