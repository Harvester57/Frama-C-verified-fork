#include <stdio.h>

static int f_vla(int n, int x) {
  int r = 0;
  {
    int vla[n];
    vla[0] = 42;
    switch (x) {
      case 1: r = vla[0]; break;
      default: goto out;
    }
    r += 1;
  }
out:
  return r;
}

int main(void) {
  int r0 = f_vla(4, 0);
  int r1 = f_vla(4, 1);
  if (r0 == 0 && r1 == 43) {
    printf("EXEC_OK KSA_ANA_01\n");
    return 0;
  }
  return 1;
}
