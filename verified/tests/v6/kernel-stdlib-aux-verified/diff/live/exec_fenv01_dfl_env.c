#include <fenv.h>
#include <stdio.h>

int main(void) {
  int r1 = fesetenv(FE_DFL_ENV);
  int r2 = feupdateenv(FE_DFL_ENV);
  int t0 = fetestexcept(0);
  (void)feraiseexcept(FE_DIVBYZERO);
  int raised = (fetestexcept(FE_DIVBYZERO) != 0);
  int ovf = (fetestexcept(FE_OVERFLOW) == 0);
  fenv_t env;
  int r3 = fegetenv(&env);
  int r4 = fesetenv(&env);
  if (r1 == 0 && r2 == 0 && t0 == 0 && raised && ovf && r3 == 0 && r4 == 0) {
    printf("EXEC_OK KSA_FENV_01\n");
    return 0;
  }
  return 1;
}
