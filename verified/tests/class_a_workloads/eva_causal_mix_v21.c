#include <__fc_builtin.h>

extern void Frama_C_builtin_split(int, int);

volatile int nondet_mix;
int g_int = 7;
float g_f32;

int entry_eva_mix(void) {
  int acc = 0;
  /*@ loop invariant 0 <= i <= 4;
      loop assigns i, acc; */
  for (int i = 0; i < 4; i++) {
    acc += i;
  }

  /* Hits Eva_infra_core_rocq.api_int_to_f32_single under equality domain (-no-constfold). */
  float u = Frama_C_float_interval(0.0f, 200.0f);
  float v = u + (float)100;
  float w = u + 100.0f;
  int eq_f32 = (v == w);
  float diff_f32 = v - w;
  Frama_C_show_each_f32(eq_f32, diff_f32);
  /*@ check eq_f32_fold: eq_f32 == 1; */

  /* Hits Cil_core_rocq.api_long_to_single_bits under -constfold (#201). */
  long long x201 = (long long)(float)18014399583223809LL;
  /*@ check x201_exact: x201 == 18014400656965632LL; */

  /* Hits Builtins_float_core_rocq.api_aux_split. */
  int sp = Frama_C_interval(0, 3);
  Frama_C_builtin_split(sp, 4);

  /* Hits Logic_eval_ext_core_rocq.api_extremum with non-empty below/above subranges. */
  int lo = Frama_C_interval(0, 2);
  int hi = Frama_C_interval(4, 6);
  /*@ check extremum_imprecise: \max(lo, hi, \lambda integer i; i) == 4; */

  /* Hits Cvalue_core_rocq.api_assume_pointer on Base.null (Empty validity). */
  int *p = (int *)0;
  if (nondet_mix) {
    p = &g_int;
  }
  int *q = p + 1;
  if (q == &g_int + 1) {
    acc += 1;
  }

  /* Hits Numerors_core_rocq.api_value_constant on inexact binary32 literals. */
  float fa = 0.1f;
  float fb = fa + 0.2f;
  /*@ check num_f32: fb > 0.0f; */

  return acc + sp + eq_f32 + (int)diff_f32 + (int)(x201 > 0) + (int)(g_f32 > 0.0f) + (int)fb;
}

int main(void) {
  return entry_eva_mix();
}
