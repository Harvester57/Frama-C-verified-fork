/* Genuine C99 + ACSL WP workload exercising:
     - Wp_qed_core_rocq.api_f32_to_bool (CodeSemantics.f32_const_to_bool on
       exact float32 constant expressions under -no-constfold -wp-model +float)
     - Wp_qed_core_rocq.api_f32_round_of_real (Cfloat.round_f32_of_real_bits)
     - Wp_qed_core_rocq.api_qed_eq_acst_aset (Qed.Term.qed_eq_acst_aset_check
       on uninitialized local array initialization maps)

   Target CLI:
     (1) frama-c -no-unicode -no-constfold -wp -wp-model +float \
           -wp-prover qed -wp-cache none wp_qed_f32_bool_and_init.c
     (2) frama-c -no-unicode -wp -wp-model Typed+var \
           -wp-prover qed -wp-cache none wp_qed_f32_bool_and_init.c
*/

/*@
  assigns \nothing;
  ensures \result == 1;
*/
int f32_lnot_and_cond(void) {
  int a = !(0.5f + 0.25f);
  int b = !(0.5f - 0.5f);
  int c = 0;
  if (0.5f + 0.25f) {
    c = 1;
  }
  return c + b - a - 1;
}

/*@
  requires x == 0.5f;
  assigns \nothing;
  ensures (float)((real)x) == 0.5f;
  ensures (float)((real)(0.5f + 0.25f)) == 0.75f;
*/
float f32_round_real_prop(float x) {
  return x;
}

/*@
  requires 0 <= idx < 4;
  assigns \nothing;
*/
int local_arr_init_check(int idx) {
  int a[4];
  a[idx] = 0;
  /*@ check \initialized(a + (0..3)); */
  return a[idx];
}
