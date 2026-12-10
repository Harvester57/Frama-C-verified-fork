#include <stddef.h>
#include <stdio.h>

struct S {
  unsigned char a : 3;
  volatile unsigned char v : 5;
  int extra;
};

static struct S s;

int main(void) {
  volatile unsigned char *p = (volatile unsigned char *)&s;
  *p = 0;
  unsigned char r = *p;
  if (r == 0 && offsetof(struct S, extra) == 4 && sizeof(struct S) == 8) {
    printf("EXEC_OK KSA_ANA_03\n");
    return 0;
  }
  return 1;
}
