/* Issue #236: Logic_utils.numeric_coerce strips (double) cast around inexact
 * literal 0.1 to exact rational 1/10, making WP prove division_by_zero Valid
 * even though x != 0.1 evaluates to 0 at runtime (trap). */
double x;

int f(void) {
  x = 0.1;
  return 10 / (x != 0.1);
}
