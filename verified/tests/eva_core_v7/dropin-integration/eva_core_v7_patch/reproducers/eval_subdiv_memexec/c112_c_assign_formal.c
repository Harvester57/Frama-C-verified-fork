#include <__fc_builtin.h>
void set5(int a) {
  a = 5;
  if (a != 5) for (;;);
  Frama_C_show_each_a_in_callee(a);
}
int main(void) {
  int y = Frama_C_interval(0, 9);
  set5(y);
  Frama_C_show_each_y_after_call(y);
  return 0;
}
