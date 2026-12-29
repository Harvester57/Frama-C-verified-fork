/* Audited C99 IEEE-754 directed-rounding stubs for Float_shim.
   Compile with: -O2 -fPIC -frounding-math -Wall -Wextra -Werror
   Enables #pragma STDC FENV_ACCESS ON on Clang (and #pragma fenv_access (on)
   on MSVC); GCC emits -Wunknown-pragmas for STDC FENV_ACCESS, so GCC relies
   on -frounding-math plus the volatile float/double barriers below. Saves and
   restores fegetround() around every directed-rounding operation so the
   compiler cannot constant-fold or reorder floating-point instructions across
   fesetround(). Binary32 (prec=24, emax=128) operations execute in native C
   float to avoid double-rounding on subnormals, division, and square root. */

#include <fenv.h>
#include <math.h>
#include <caml/alloc.h>
#include <caml/mlvalues.h>

#if defined(__clang__)
#pragma STDC FENV_ACCESS ON
#elif defined(_MSC_VER)
#pragma fenv_access (on)
#endif
#ifdef __FAST_MATH__
#error "float_shim_stubs.c must not be compiled with -ffast-math"
#endif

static int mode_to_fe(int m) {
  switch (m) {
    case 1: return FE_TOWARDZERO;
    case 2: return FE_DOWNWARD;
    case 3: return FE_UPWARD;
    default: return FE_TONEAREST;
  }
}

static int enter_round(int mode, int *saved_out) {
  int fe = mode_to_fe(mode);
  int saved = fegetround();
  *saved_out = saved;
  if (saved != fe) {
    fesetround(fe);
    return 1;
  }
  return 0;
}

static void leave_round(int changed, int saved) {
  if (changed) {
    fesetround(saved);
  }
}

CAMLprim value fval_shim_binop_f32(value v_mode, value v_op, value v_a, value v_b) {
  int mode = Int_val(v_mode);
  int op = Int_val(v_op);
  volatile float va = (float)Double_val(v_a);
  volatile float vb = (float)Double_val(v_b);
  int saved = FE_TONEAREST;
  int changed = enter_round(mode, &saved);
  volatile float vr;
  switch (op) {
    case 0: vr = va + vb; break;
    case 1: vr = va - vb; break;
    case 2: vr = va * vb; break;
    case 3: vr = va / vb; break;
    default: vr = NAN; break;
  }
  float res = vr;
  leave_round(changed, saved);
  return caml_copy_double((double)res);
}

CAMLprim value fval_shim_binop_f64(value v_mode, value v_op, value v_a, value v_b) {
  int mode = Int_val(v_mode);
  int op = Int_val(v_op);
  volatile double va = Double_val(v_a);
  volatile double vb = Double_val(v_b);
  int saved = FE_TONEAREST;
  int changed = enter_round(mode, &saved);
  volatile double vr;
  switch (op) {
    case 0: vr = va + vb; break;
    case 1: vr = va - vb; break;
    case 2: vr = va * vb; break;
    case 3: vr = va / vb; break;
    default: vr = NAN; break;
  }
  double res = vr;
  leave_round(changed, saved);
  return caml_copy_double(res);
}

CAMLprim value fval_shim_sqrt_f32(value v_mode, value v_a) {
  int mode = Int_val(v_mode);
  volatile float va = (float)Double_val(v_a);
  int saved = FE_TONEAREST;
  int changed = enter_round(mode, &saved);
  volatile float vr = sqrtf(va);
  float res = vr;
  leave_round(changed, saved);
  return caml_copy_double((double)res);
}

CAMLprim value fval_shim_sqrt_f64(value v_mode, value v_a) {
  int mode = Int_val(v_mode);
  volatile double va = Double_val(v_a);
  int saved = FE_TONEAREST;
  int changed = enter_round(mode, &saved);
  volatile double vr = sqrt(va);
  double res = vr;
  leave_round(changed, saved);
  return caml_copy_double(res);
}

CAMLprim value fval_shim_conv_f64_to_f32(value v_mode, value v_a) {
  int mode = Int_val(v_mode);
  volatile double va = Double_val(v_a);
  int saved = FE_TONEAREST;
  int changed = enter_round(mode, &saved);
  volatile float vr = (float)va;
  float res = vr;
  leave_round(changed, saved);
  return caml_copy_double((double)res);
}

CAMLprim value fval_shim_round_int(value v_op, value v_a) {
  int op = Int_val(v_op);
  volatile double va = Double_val(v_a);
  volatile double vr;
  switch (op) {
    case 0: vr = floor(va); break;
    case 1: vr = ceil(va); break;
    case 2: vr = trunc(va); break;
    case 3: vr = round(va); break;
    default: vr = NAN; break;
  }
  return caml_copy_double(vr);
}
