/* Paired sound control for BuiltinsFloat_core #107:
   in-range split level (8) splits x in [0..3] into singletons, while
   insufficient split level (2) preserves y in [0..3] unsplit. */
#include "__fc_builtin.h"

extern void Frama_C_builtin_split(long long v, long long card);

int main(void)
{
  int x = Frama_C_interval(0, 3);
  Frama_C_builtin_split(x, 8);
  Frama_C_show_each_split_x(x);
  int y = Frama_C_interval(0, 3);
  Frama_C_builtin_split(y, 2);
  Frama_C_show_each_unsplit_y(y);
  return 0;
}
