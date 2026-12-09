#include <stdlib.h>
struct Flex {
  int n;
  int data[];
};
void f(void) {
  struct Flex *p = calloc(1, sizeof(struct Flex) + 4 * sizeof(int));
  (void)p;
}
