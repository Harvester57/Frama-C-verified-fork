/* Genuine C99 workload exercising Eva Engine / Infrastructure / Subdivision /
   Eval-Transfer / Eva-Glue / Domain-Product v20 verified operations:
     - Eva_infra_core_rocq: api_abstract_{min,max,cardinal}_range,
       api_int_to_f32_single, api_build_field_typedef, api_const_fold_land_val,
       api_need_cast_ptr, api_need_cast_ulong_to_ptr
     - Subdivided_eval_rocq: api_split_itv, api_cv_f32_range, api_cv_f64_range,
       api_split_fval32, api_split_fval64, api_cv_contains_non_zero,
       api_enumerate_ival, api_split_ival
     - Eval_transfer_core_rocq: bf_abs, inject_range, et_alarm_code,
       et_switch_cases, et_switch_default
     - Eva_glue_core_rocq: api_user_set, api_prec_set, api_slevel_of_precision,
       api_status_join
     - Domain_product_core_rocq: api_status_inter, api_fmode_parse,
       api_fmode_print_fixed, api_mode_to_chars, api_mode_narrow

   Target CLI:
     (1) frama-c -no-unicode -eva -eva-subdivide-non-linear 8 \
           -warn-special-float none eva_engine_v20_subdiv_modes.c
     (2) frama-c -no-unicode -eva -eva-precision 3 -eva-slevel 10 \
           -warn-special-float none eva_engine_v20_subdiv_modes.c
     (3) frama-c -no-unicode -eva -eva-precision 2 -eva-widening-delay 4 \
           -warn-special-float none eva_engine_v20_subdiv_modes.c
     (4) frama-c -no-unicode -eva -eva-domains cvalue,sign,equality \
           -eva-domains-function equality:helper+rwR,equality:helper+rw,equality:main-,equality:sw_test \
           -warn-special-float none eva_engine_v20_subdiv_modes.c
*/

#include "__fc_builtin.h"

typedef struct {
  int a;
  int b;
} pair_t;

typedef pair_t pair_alias_t;

struct bitfields_s {
  unsigned f : 4;
  int s : 5;
};

static int sw_test(int k) {
  int out = 0;
  switch (k) {
    case 0:
      out = 10;
      break;
    case 1:
      out = 20;
      break;
    case 2:
      out = 30;
      break;
    default:
      out = -1;
      break;
  }
  return out;
}

static int helper(int x, int y) {
  long long mn = Frama_C_abstract_min(x);
  long long mx = Frama_C_abstract_max(x);
  long long cd = Frama_C_abstract_cardinal(x);

  float f1 = (float)42;
  float f2 = (float)16777217;

  int c1 = (1 && 2);
  int c2 = (0 && x);

  pair_alias_t p;
  p.a = x;
  p.b = y;

  struct bitfields_s bf;
  bf.f = (unsigned)(x & 0xf);
  bf.s = (y & 0x7);

  int *p1 = (int *)(unsigned long)&x;
  char *p2 = (char *)(int *)&x;
  void *p3 = (void *)(unsigned long)&y;

  /*@ check x >= -5; */
  /*@ check x > 5; */
  /*@ check y < -100; */

  int alarm_acc = 0;
  int pick = Frama_C_interval(0, 3);
  if (pick == 0) {
    alarm_acc = x * 1000000000;
  } else if (pick == 1) {
    alarm_acc = 100 / y;
  } else if (pick == 2) {
    alarm_acc = x << (y + 35);
  } else {
    alarm_acc = p.a + p.b;
  }

  return (int)(mn + mx + cd) + (int)(f1 > 0.0f) + (int)(f2 > 0.0f) + c1 + c2
         + (int)bf.f + bf.s + (*p1) + (int)(p2 != (char *)0)
         + (int)(p3 != (void *)0) + alarm_acc;
}

static int subdiv_nonlinear(void) {
  float f = Frama_C_float_interval(0.0f, 4.0f);
  float fr = f * f - 2.0f * f;

  double d = Frama_C_double_interval(0.0, 4.0);
  double dr = d * d - 2.0 * d;

  int even = 2 * Frama_C_interval(0, 10);
  int nl = even * even - 4 * even;

  int k = Frama_C_interval(0, 4);
  int nz = ((k * k - 2 * k) != 0);
  if (!(k * k == 4)) {
    nz += 1;
  }

  return (fr >= -2.0f) + (dr >= -2.0) + (nl >= -4) + nz;
}

int main(void) {
  int x1 = Frama_C_interval(0, 10);
  int y1 = Frama_C_interval(-5, 3);
  int r1 = helper(x1, y1);

  int x2 = Frama_C_interval(-5, 3);
  int y2 = Frama_C_interval(1, 6);
  int r2 = helper(x2, y2);

  int sw = sw_test(Frama_C_interval(0, 4));
  int nl = subdiv_nonlinear();
  return r1 + r2 + sw + nl;
}
