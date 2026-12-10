#include <__fc_builtin.h>
struct S { unsigned u3 : 3; } s;
void f(int x) {
  s.u3 = x;
  if (s.u3 == 1) {
    Frama_C_show_each_x(x);
  }
}
int main(void) {
  f(Frama_C_interval(0, 15));
  return 0;
}
