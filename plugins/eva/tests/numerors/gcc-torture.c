#include "__fc_builtin.h"

int fnear (float x, float y) {
  Frama_C_domain_show_each(x, y);
  float t = x - y;
  return t == 0 || x / t > 1000000.0;
}

int main(void) {
  if (!fnear ((float)(~0), (float) ~0))
    abort();
}
