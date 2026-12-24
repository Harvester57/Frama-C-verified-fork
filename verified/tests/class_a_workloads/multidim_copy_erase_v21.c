#include <stdint.h>

struct Pair {
  int a;
  int b;
};

volatile int vcond;

int main(void) {
  struct Pair s1 = { 1, 2 };
  struct Pair s2 = { 3, 4 };
  struct Pair dst = { 10, 20 };
  struct Pair *p_abs = (struct Pair *)(uintptr_t)0x1000u;
  dst = *p_abs;
  struct Pair *p_garb = (struct Pair *)((uintptr_t)&s1 ^ (uintptr_t)&s2);
  if (vcond) dst = *p_garb;
  return dst.a + dst.b;
}
