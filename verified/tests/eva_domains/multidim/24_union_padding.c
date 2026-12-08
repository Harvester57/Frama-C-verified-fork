/* Issue #24: Typed_memory.raw drops union padding/residue on active member.
 * u.i is 0x01020300 or 0x01020301; when u.c == 0, u.i == 0x01020300 (reachable).
 * Native multidim marks the branch Dead (unsound); verified-multidim keeps it reachable. */
#include <__fc_builtin.h>

union U { char c; int i; };

int main(void) {
  union U u;
  u.i = Frama_C_interval(0, 1) ? 0x01020300 : 0x01020301;
  if (u.c == 0) {
    int x = u.i;
    /*@ assert x == 0x01020300; */
    return x == 0x01020300 ? 0 : 1;
  }
  return 0;
}
