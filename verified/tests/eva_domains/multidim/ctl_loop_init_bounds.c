/* Control: large zero-initialized array overwritten in a loop.
 * With -eva-auto-loop-unroll 0, cvalue merges {0; 42} and leaves v == 42 Unknown;
 * native multidim and verified-multidim both prove Valid. */
#include <__fc_builtin.h>

#define N 200

int main(void) {
  int a[N] = {0};
  for (int i = 0; i < N; i++) {
    a[i] = 42;
  }
  int k = Frama_C_interval(0, N - 1);
  int v = a[k];
  /*@ assert v == 42; */
  return v;
}
