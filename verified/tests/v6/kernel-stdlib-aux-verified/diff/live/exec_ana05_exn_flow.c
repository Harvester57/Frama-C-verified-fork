#include <stdio.h>

/* Reference model of C++ nested try/catch(...) rethrow semantics in C99:
 * inner throw 1 enters inner catch(...), then rethrow enters outer catch(int). */
int main(void) {
  int caught_inner = 0;
  int caught_outer = 0;
  int exn_active = 1;
  int exn_val = 1;
  if (exn_active) {
    caught_inner = 1;
    /* rethrow keeps exn_active = 1 and exn_val = 1 */
  }
  if (exn_active) {
    caught_outer = exn_val;
    exn_active = 0;
  }
  if (caught_inner == 1 && caught_outer == 1 && exn_active == 0) {
    printf("EXEC_OK KSA_ANA_05\n");
    return 0;
  }
  return 1;
}
