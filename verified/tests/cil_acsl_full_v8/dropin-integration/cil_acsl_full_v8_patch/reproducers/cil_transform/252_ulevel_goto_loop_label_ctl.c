/* Control for #252: label on statement preceding the loop; prints 5 7. */
#include <stdio.h>
int main(void)
{
  int i = 0, n = 0;
L:
  ;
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
