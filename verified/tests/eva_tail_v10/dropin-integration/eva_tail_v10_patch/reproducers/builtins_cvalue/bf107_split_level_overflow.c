/* Drop-In v10 reproducer for BuiltinsFloat_core #107 (bug_split_level_overflow):
   Frama_C_builtin_split with split level >= 2^62 raises uncaught Z.Overflow
   in Z.to_int on native Frama-C (exit 125). Patched Frama-C validates the
   arbitrary-precision Z level via Builtins_float_core_rocq.api_aux_split and
   splits x cleanly into {0}, {1}, {2}, {3} (exit 0). */
#include "__fc_builtin.h"

extern void Frama_C_builtin_split(long long v, long long card);

int main(void)
{
  int x = Frama_C_interval(0, 3);
  Frama_C_builtin_split(x, 0x4000000000000000LL);
  Frama_C_show_each_x(x);
  return 0;
}
