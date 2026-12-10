#include <__fc_builtin.h>
int outer_val = 0;
int helper(int n) {
  int v[n];
  v[0] = 99;
  return v[0];
}
int main(void) {
  int n = Frama_C_interval(2, 4);
  int v[n];
  v[0] = 42;
  int h = helper(n);
  outer_val = v[0] + h;
  /*@ assert outer_val == 141; */
  return outer_val;
}
