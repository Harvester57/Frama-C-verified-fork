/* Standalone reproducer of bug_stale_status_after_tuning_revert:
   frama-c -no-unicode -eva -main m1 repro_stale_status.c \
     -then -eva-slevel 40 -then -eva-slevel 0 -then -main m2 -then -report
   With Emitter_with_properties.hash fixed to Usable_emitter.hash, the stale
   Valid status from m1 is properly evicted on -main m2 instead of surviving. */
#ifdef REPRO_CONCRETE
#include <stdio.h>
static int nondet = 3;
#else
volatile int nondet;
#endif
int g;
void f(int x)
{
    int i = x;
#ifdef REPRO_CONCRETE
    if (!(i != 3)) { printf("concrete: assertion i != 3 fails in f for x = %d\n", x); }
#endif
    /*@ assert i != 3; */
    g = i;
}
void m1(void)
{
    g = 1;
}
void m2(void)
{
    int v = nondet;
    if (v >= 0 && v <= 5) {
        f(v);
    }
}
#ifdef REPRO_CONCRETE
int main(void) { m2(); return 0; }
#endif
