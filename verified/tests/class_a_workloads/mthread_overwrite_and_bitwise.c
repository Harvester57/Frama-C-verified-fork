/* Genuine C99 embedded interrupt-concurrency workload exercising Eva mthread
   interference injection (Dom.overwrite across inout, verified-sign,
   verified-symbolic-locs, verified-gauges) and Mt_domain Value.hash on
   verified-bitwise.

   Target CLI:
     frama-c -no-unicode -eva -mthread -mt-interrupt-handlers isr_handler \
       -eva-domains cvalue,inout,verified-sign,verified-symbolic-locs,verified-gauges,verified-bitwise \
       -eva-warn-key experimental=inactive -machdep x86_64 \
       mthread_overwrite_and_bitwise.c
*/

volatile int hw_reg;
int shared_counter = 0;
unsigned int shared_flags = 1u;
int shared_acc = 0;

void isr_handler(void) {
  shared_counter = shared_counter + 1;
  shared_flags = (shared_flags << 1) | 1u;
  if (hw_reg > 0) {
    shared_acc = shared_counter + 2;
  }
}

int main(void) {
  int *p_counter = &shared_counter;
  int sum = 0;

  shared_counter = 1;
  shared_flags = 3u;

  for (int i = 0; i < 4; i++) {
    *p_counter = *p_counter + i;
    shared_flags = (shared_flags >> 1) ^ (unsigned int)i;
    sum += shared_acc + *p_counter;
  }

  return sum + (int)(shared_flags & 0xfu);
}
