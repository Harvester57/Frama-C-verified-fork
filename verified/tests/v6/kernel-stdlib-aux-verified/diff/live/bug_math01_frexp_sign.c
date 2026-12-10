#include <math.h>

int main(void) {
  int e = 0;
  double r = frexp(-2.0, &e);
  /*@ assert bug_frexp_ge_half: r >= 0.5; */
  if (r < 0.0) {
    /*@ assert bug_frexp_dead: \false; */
    return 1;
  }
  return 0;
}
