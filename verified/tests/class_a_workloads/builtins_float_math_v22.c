/* Workload exercising Builtins_float_core_rocq (api_remove_special,
   api_builtin_arity1_double, api_builtin_arity1_float,
   api_builtin_arity2_double, api_builtin_arity2_float,
   api_sqrt, api_floor, api_ceil, api_trunc, api_round) and preserving
   Fval_core_rocq (sqrtf, floorf, ceilf, truncf, roundf).
   Run: frama-c -no-unicode -eva -eva-builtins-auto builtins_float_math.c */

#include <math.h>

volatile double vd;
volatile float vf;

double test_double_builtins(void) {
  double x = vd;
  double y = vd;
  if (!(x >= -1.0 && x <= 9.0)) return 0.0;
  if (!(y >= 1.0 && y <= 4.0)) return 0.0;

  double r_sqrt = sqrt(x);
  double r_floor = floor(x);
  double r_ceil = ceil(x);
  double r_trunc = trunc(x);
  double r_round = round(x);
  double r_pow = pow(y, 2.0);
  double r_fmod = fmod(y, 1.5);
  double r_atan2 = atan2(y, 1.0);
  return r_sqrt + r_floor + r_ceil + r_trunc + r_round + r_pow + r_fmod + r_atan2;
}

float test_float_builtins(void) {
  float x = vf;
  float y = vf;
  if (!(x >= 0.25f && x <= 9.0f)) return 0.0f;
  if (!(y >= 1.0f && y <= 4.0f)) return 0.0f;

  float r_sqrt = sqrtf(x);
  float r_floor = floorf(x);
  float r_ceil = ceilf(x);
  float r_trunc = truncf(x);
  float r_round = roundf(x);
  float r_pow = powf(y, 2.0f);
  float r_fmod = fmodf(y, 1.5f);
  float r_atan2 = atan2f(y, 1.0f);
  return r_sqrt + r_floor + r_ceil + r_trunc + r_round + r_pow + r_fmod + r_atan2;
}

int main(void) {
  double d = test_double_builtins();
  float f = test_float_builtins();
  return (d > 0.0 && f > 0.0f) ? 1 : 0;
}
