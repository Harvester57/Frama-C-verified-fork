#include <stdint.h>

/*@ requires 0 <= x < 100;
    ensures (uintptr_t)(void*)x == x; */
uintptr_t f_ptr_mod(uintptr_t x) {
  return (uintptr_t)(void *)x;
}

/*@ lemma ptr_mod_edge: \forall uint64_t x; (uintptr_t)(void *)(x + 1) == x + 1; */
