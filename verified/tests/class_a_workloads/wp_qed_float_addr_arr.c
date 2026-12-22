/* Genuine C99 + ACSL WP verification workload exercising clean Class C
   WpQed_core operations:
     - api_addr_of_int_trunc / api_int_of_addr_trunc (MemAddr.trunc_int_of_addr_const)
     - api_f32_round_of_real (Cfloat.round_f32_of_real_bits under -wp-model +float)
     - api_f32_to_bool (CodeSemantics.f32_const_to_bool under -wp-model +float)
     - api_qed_eq_acst_aset (Qed.Term.qed_eq_acst_aset_check on array init map)

   Target CLI:
     frama-c -no-unicode -wp -wp-model Typed+cast -wp-prover qed -wp-cache none \
       wp_qed_float_addr_arr.c
     frama-c -no-unicode -wp -wp-model +float -wp-prover qed -wp-cache none \
       wp_qed_float_addr_arr.c
*/

#include <stdint.h>

/*@
  assigns \nothing;
  ensures \result == 4096;
*/
uintptr_t addr_roundtrip_const(void) {
  int *p = (int *)(uintptr_t)4096;
  return (uintptr_t)p;
}

/*@
  assigns \nothing;
  ensures \result == (float)0.5f;
*/
float f32_round_var(void) {
  float f = 0.5f;
  /*@ assert (float)((real)f) == f; */
  /*@ assert \round_float(\NearestEven, (real)f) == f; */
  return f;
}

/*@
  assigns \nothing;
  ensures \result == 1;
*/
int f32_var_lnot(void) {
  float z = 0.0f;
  float nz = 1.5f;
  int a = !z;
  int b = !nz;
  return a - b;
}

struct arr_box {
  int data[4];
};

/*@
  requires 0 <= idx < 4;
  assigns \nothing;
  ensures \result == 0;
*/
int qed_acst_aset_prop(int idx) {
  struct arr_box b1;
  b1.data[idx] = 0;
  /*@ check \initialized(&b1); */
  return b1.data[idx];
}
