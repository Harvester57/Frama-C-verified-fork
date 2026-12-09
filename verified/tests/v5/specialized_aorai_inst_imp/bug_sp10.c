#include <string.h>
int test_memmove(void) {
  int a[3] = {1, 2, 3};
  memmove(a + 1, a, 2 * sizeof(int));
  //@ assert a[2] == 1;
  return a[2];
}
int main(void) {
  return test_memmove();
}
