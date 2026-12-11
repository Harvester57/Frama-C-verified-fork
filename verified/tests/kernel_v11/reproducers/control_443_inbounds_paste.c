/* Paired C99 Eva test for #443 (OOB paste -> Bottom) and in-bounds control. */
#include <string.h>

struct pair { int a; int b; };

int main(void) {
  struct pair src = { 11, 22 };
  struct pair dst = { 0, 0 };
  memcpy(&dst, &src, sizeof(struct pair));
  int res = dst.a + dst.b;
  return res;
}
