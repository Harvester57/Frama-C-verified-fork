/* Control: two-segment zero-initialized array with explicit array_partition.
 * Prefix [0..99] is 10; suffix [100..199] is 20.
 * With -eva-auto-loop-unroll 0, cvalue leaves v == 10 Unknown;
 * native multidim and verified-multidim both prove Valid. */
#include <__fc_builtin.h>

#define N 200

int main(void) {
  int a[N] = {0};
  /*@ array_partition a, 0, 100, 200; */
  for (int i = 0; i < 100; i++) {
    a[i] = 10;
  }
  for (int i = 100; i < N; i++) {
    a[i] = 20;
  }
  int p = Frama_C_interval(0, 99);
  int v = a[p];
  /*@ assert v == 10; */
  return v;
}
