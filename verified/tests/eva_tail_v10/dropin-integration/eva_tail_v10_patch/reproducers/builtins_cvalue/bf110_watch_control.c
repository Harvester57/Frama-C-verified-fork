/* Paired sound control for BuiltinsFloat_core #110:
   Frama_C_watch_value with constant size and count registers the watchpoint
   normally and completes cleanly without aborting. */
#include "__fc_builtin.h"

int main(void)
{
  int x = 3;
  Frama_C_watch_value(&x, sizeof(x), 3, 10);
  x = 3;
  x = 4;
  Frama_C_show_each_watch_ctrl(x);
  return x;
}
