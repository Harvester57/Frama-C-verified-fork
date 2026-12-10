/* Drop-In v10 reproducer for BuiltinsFloat_core #110 (bug_watch_outside_fatal):
   Frama_C_watch_value with non-constant size raises Outside_builtin_possibilities,
   which Eva escalates to Self.fatal (exit 4) on native Frama-C. Patched Frama-C
   routes watchpoint registration through Builtins_float_core_rocq.api_add_watch,
   emitting a warning and preserving the analysis state (exit 0). */
#include "__fc_builtin.h"

int main(void)
{
  int x = 3;
  Frama_C_watch_value(&x, Frama_C_size_t_interval(1, 4), 3, 2);
  x = 4;
  Frama_C_show_each_after_watch(x);
  return x;
}
