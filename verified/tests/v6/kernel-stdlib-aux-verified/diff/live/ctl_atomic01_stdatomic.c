#include <stdatomic.h>

int main(void) {
  atomic_int arr[3] = {1, 2, 3};
  atomic_int *p = arr;
  atomic_store(p, 99);
  p++;
  /*@ assert ctl_unsigned_load: p == &arr[1]; */
  return (p == &arr[1]) ? 0 : 1;
}
