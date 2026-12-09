#include <string.h>
int test_memset_arr(void) {
  char a[2][4] = {{0, 0, 0, 0}, {0, 0, 0, 0}};
  memset(a, 1, 6);
  //@ assert a[1][0] == 0;
  return a[1][0];
}
int main(void) {
  return test_memset_arr();
}
