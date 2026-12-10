/* Issue #252: -ulevel copies goto to labelled loop with dangling target
   (goto __invalid_label); patched output compiles with -Wall -Werror and prints 5 7. */
#include <stdio.h>
int main(void)
{
  int i = 0, n = 0;
L:
  while (i < 5) {
    i++;
    n++;
    if (n == 2) {
      i = 0;
      goto L;
    }
  }
  printf("%d %d\n", i, n);
  return 0;
}
