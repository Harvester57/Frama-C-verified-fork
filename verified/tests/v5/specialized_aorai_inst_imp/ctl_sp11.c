#include <string.h>
int test_memset_int(void) {
  int a[2] = {0, 0};
  memset(a, 0, 6);
  return a[1];
}
int main(void) {
  return test_memset_int();
}
