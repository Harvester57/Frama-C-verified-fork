/* Genuine C99 workload exercising Eva traces domain post-analysis loop
   handling (Eva_ext_traces.post_analysis_should_emit).

   Target CLI:
     frama-c -no-unicode -eva -eva-domains traces -eva-traces-project \
       -eva-slevel 4 traces_open_loop.c
*/

int main(void) {
  int i = 0;
  int sum = 0;

  while (1) {
    sum += i;
    i++;
    if (i == 3) {
      return sum;
    }
  }
}
