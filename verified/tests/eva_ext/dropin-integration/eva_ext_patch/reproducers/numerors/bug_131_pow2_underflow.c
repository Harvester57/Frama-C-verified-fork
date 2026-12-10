#include "__fc_builtin.h"
int main(void) {
  double p = 0.5;
  double t;
  p = p * p; p = p * p; p = p * p; p = p * p; p = p * p;
  t = p;
  p = p * p; p = p * p; p = p * p; p = p * p; p = p * p;
  double q = p * t;
  q = q * 0.25; q = q * 0.25; q = q * 0.25;
  q = q * 0.25; q = q * 0.25; q = q * 0.25;
  q = q * 0.25; q = q * 0.25; q = q * 0.25;
  /* q = 2^-1074, the smallest subnormal; q * 0.5 rounds to +0 */
  double y = q * 0.5;
  /* scale back by 2^1024 * 2^32 = 2^1056: exact power-of-two products */
  double m = 2.0;
  m = m * m; m = m * m; m = m * m; m = m * m; m = m * m;
  double big = m;
  m = m * m; m = m * m; m = m * m; m = m * m;
  /* m = 2^512, big = 2^32 */
  double w = y * m;
  w = w * m;
  w = w * big;
  double c = 3.0 * 0.5;   /* control: normal range, exact */
  Frama_C_domain_show_each(y, w);
  Frama_C_show_each(y, w);
  return 0;
}
