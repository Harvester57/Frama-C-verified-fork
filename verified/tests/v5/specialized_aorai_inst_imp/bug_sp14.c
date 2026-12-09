#include <stddef.h>
static int my_flag = 0;
void *memcpy(void *d, const void *s, size_t n) {
  (void)s;
  (void)n;
  my_flag = 1;
  return d;
}
int test_memcpy(void) {
  int a[1] = {0};
  int b[1] = {42};
  my_flag = 0;
  memcpy(a, b, sizeof(int));
  //@ assert my_flag == 0;
  return my_flag;
}
int main(void) {
  return test_memcpy();
}
