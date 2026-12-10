/* Reproducer for #412: printf %.*s / %.3s preconditions and scanf
   return-guarded \initialized postconditions (excluding %n per C99 7.19.6.2p12)
   generated via Kernel_stdlib_aux_core_rocq symbolic ACSL formula plans. */
#include <stdio.h>

int test_412(int n, const char *s) {
  int x = 0;
  int cnt = 0;
  int y = 0;
  printf("%.*s", n, s);
  printf("%.3s", s);
  int r = scanf("%d %n %d", &x, &cnt, &y);
  return r + x + cnt + y;
}
