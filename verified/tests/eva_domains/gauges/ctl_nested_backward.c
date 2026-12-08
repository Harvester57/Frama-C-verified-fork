/* Control for verified-gauges: backward loop-counter reduction (api_assume)
   with non-singleton initial value.

   Concretely: i starts at 5 or 6 and increments by 7 while i <= 44, executing
   exactly 6 iterations in both cases, so j == 6 at loop exit.

   cvalue alone widens j past 6 (leaving ok == 1 Unknown); both native gauges
   and verified-gauges bound the iteration count backward via update/api_assume
   and prove ok == 1 Valid via extract_lval. */
volatile int v;
int main(void) {
  int i = v ? 5 : 6;
  int j = 0;
  while (i <= 44) {
    i += 7;
    j += 1;
  }
  int ok = (j == 6);
  /*@ assert ok == 1; */
  return ok;
}
