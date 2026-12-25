/* Workload exercising Subdivided_eval_rocq (api_cv_contains_non_zero and
   subdivided evaluation on integer and negative float non-linear conditions).
   Run: frama-c -no-unicode -eva -eva-subdivide-non-linear 16 subdiv_non_linear.c */

volatile int v;
volatile double vd;

int main(void) {
  int x = v;
  int r = 0;
  if (x >= 0 && x <= 5) {
    if (x * x - 4 * x + 3 == 0) {
      r = x;
    } else {
      r = -1;
    }
    if (x * x - x >= 0) {
      r += 1;
    }
    if (x >= 0 && x <= 4) {
      int z = 100 / (x * x - 4 * x + 4);
      r += z;
    }
  }
  double d = vd;
  if (d >= -4.0 && d <= -1.0) {
    /* On [-4.0, -1.0], min(d * (d + 5.0) + 7.5) = 1.25 > 0.0; requires
       working subdivision on negative floating-point intervals. */
    double q = d * (d + 5.0) + 7.5;
    /*@ assert q >= 0.0; */
    if (q >= 0.0) {
      r += 1;
    }
  }
  return r;
}
