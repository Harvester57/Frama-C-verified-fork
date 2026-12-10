#include <stdatomic.h>

int main(void) {
  atomic_int x = -1;
  int neg = (atomic_load(&x) < 0);
  /*@ assert bug_signed_load_nonneg: neg == 0; */
  atomic_int arr[2] = {10, 20};
  atomic_int *p = arr;
  atomic_store(p++, 99);
  /*@ assert bug_store_double_inc: p == &arr[2]; */
  return neg;
}
