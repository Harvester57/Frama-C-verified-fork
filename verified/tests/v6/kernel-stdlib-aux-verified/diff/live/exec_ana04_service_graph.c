#include <stdio.h>

static int calls = 0;
static void A(int n);
static void B(int n);
static void C(int n);
static void A(int n) { calls++; if (n > 0) B(n - 1); }
static void B(int n) { calls++; if (n > 0) C(n - 1); }
static void C(int n) { calls++; if (n > 0) A(n - 1); }
static void R1(int n) { A(n); C(n); }
static void R2(int n) { B(n); }

int main(void) {
  R1(1);
  R2(1);
  if (calls == 6) {
    printf("EXEC_OK KSA_ANA_04\n");
    return 0;
  }
  return 1;
}
