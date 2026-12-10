#include <fenv.h>

int main(void) {
  int r1 = fesetenv(FE_DFL_ENV);
  int r2 = feupdateenv(FE_DFL_ENV);
  return (r1 == 0 && r2 == 0) ? 0 : 1;
}
