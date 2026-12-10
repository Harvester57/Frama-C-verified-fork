#include <fenv.h>

int main(void) {
  fenv_t env;
  int r1 = fegetenv(&env);
  int r2 = fesetenv(&env);
  return (r1 == 0 && r2 == 0) ? 0 : 1;
}
