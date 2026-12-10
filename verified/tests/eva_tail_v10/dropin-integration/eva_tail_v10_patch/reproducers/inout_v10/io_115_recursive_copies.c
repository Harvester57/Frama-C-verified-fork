#include <__fc_builtin.h>

int g;

void rec(int n, int *p) {
  int l;
  if (n > 0) {
    rec(n - 1, &l);
    *p = l;
  } else {
    *p = -7;
  }
}

int main(void) {
  int m;
  rec(2, &m);
  g = m;
  Frama_C_dump_each();
  return g;
}
