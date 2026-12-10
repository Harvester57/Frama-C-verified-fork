#include <stdio.h>

int main(void) {
  int x = -1;
  int neg = (__atomic_load_n(&x, __ATOMIC_SEQ_CST) < 0);
  int arr[2] = {10, 20};
  int *p = arr;
  __atomic_store_n(p++, 99, __ATOMIC_SEQ_CST);
  int a0 = __atomic_load_n(&arr[0], __ATOMIC_SEQ_CST);
  int a1 = __atomic_load_n(&arr[1], __ATOMIC_SEQ_CST);
  if (neg == 1 && p == &arr[1] && a0 == 99 && a1 == 20) {
    printf("EXEC_OK KSA_ATOMIC_01\n");
    return 0;
  }
  return 1;
}
