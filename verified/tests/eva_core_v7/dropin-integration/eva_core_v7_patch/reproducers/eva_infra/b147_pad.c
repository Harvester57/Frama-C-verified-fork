#include <__fc_builtin.h>
struct S { char c; int i; };
int main(void) {
  struct S a[2];
  a[0].c = 1; a[0].i = 2;
  a[1].c = 3; a[1].i = 4;
  int k = Frama_C_interval(0, 1);
  Frama_C_domain_show_each(a[k]);
  return a[k].c + a[k].i;
}
