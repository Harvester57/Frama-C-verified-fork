#include <string.h>
int test_memmove(void) {
  int a[4] = {1, 2, 3, 4};
  memmove(a + 2, a, 2 * sizeof(int));
  //@ assert a[2] == 1 && a[3] == 2;
  return a[3];
}
int main(void) {
  return test_memmove();
}
