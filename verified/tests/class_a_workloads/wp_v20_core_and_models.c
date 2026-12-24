/* Genuine C99 + ACSL WP v20 workload exercising:
     - Wp_region_why3_core_rocq.api_obj_path (MemZeroAlias under -wp-model zeroalias)
     - Wp_region_why3_core_rocq.api_lsr, api_bit_test, api_vnth,
       api_vrepeat, api_cdiv, api_cmod, api_separated, api_included, api_valid_rw
     - Wp_qed_core_rocq.sign_gt_zero, api_memvar_loc_lt, api_cmath_pow_simp
     - Wp_vc_core_rocq.api_norm_label_here, api_select, api_filter_var
     - Wp_backend_core_rocq.api_cache_get (-wp-cache update + replay on cache_alt_ergo_goal),
       Wp_backend_core_rocq.api_assigns_ok (-wp-model Typed+ref)

   Target CLI:
     (1) frama-c -no-unicode -wp -wp-model zeroalias -wp-prover qed -wp-cache none \
           wp_v20_core_and_models.c
     (2) frama-c -no-unicode -no-constfold -wp -wp-model Typed+ref -wp-literals \
           -wp-filter -wp-prover qed -wp-cache none wp_v20_core_and_models.c
     (3) frama-c -no-unicode -wp -wp-fct cache_alt_ergo_goal -wp-prover alt-ergo \
           -wp-timeout 5 -wp-cache update/replay -wp-cache-dir DIR wp_v20_core_and_models.c
*/

struct za_pair {
  int x;
  int y;
};

struct za_pair g_za_pair;
int g_za_arr[4];

int za_step(struct za_pair *s, int *p) {
  s->x = 1;
  g_za_pair.x = 1;
  return s->x + p[0] + g_za_arr[0];
}

/*@
  requires x > 0 && x < 1000;
  requires unused_b >= 0;
  assigns \nothing;
  ensures \result > 0;
*/
int pos_shl(int x, int unused_b) {
  (void)unused_b;
  /*@ assert (16U >> 2) == 4U; */
  /*@ assert (12 & (1 << 2)) != 0; */
  /*@ assert (17 / 5) == 3; */
  /*@ assert (17 % 5) == 2; */
  /*@ assert \nth([| 10, 20, 30 |], 1) == 20; */
  /*@ assert \nth([| 1, 2 |] *^ 2, 2) == 1; */
  return x << 1;
}

/*@
  assigns \nothing;
*/
int str_lit_and_select(void) {
  const char *s = "abcd";
  /*@ check s[0] == 'a'; */
  int r = 0;
  switch (1) {
    case 0:
      r = 10;
      break;
    case 1:
      r = 20;
      break;
    default:
      r = 30;
      break;
  }
  return r + (int)s[0];
}

/*@
  requires \valid(p);
  assigns *p;
  ensures \at(\at(*p, Pre), Here) == \old(*p);
*/
void tflat_identity(int *p) {
  *p = *p;
}

/*@
  assigns \nothing;
*/
int field_order_check(void) {
  struct za_pair s = {1, 2};
  int arr[2] = {10, 20};
  /*@ check &arr[0] < &arr[1]; */
  /*@ check (int *)&s.x < (int *)&s.y; */
  return s.x + s.y + arr[0];
}

/*@
  requires \is_finite(x);
  assigns \nothing;
  ensures \pow(2.0, 3.0) == 8.0;
  ensures \pow(x, 0.0) == 1.0;
*/
double pow_simp_check(double x) {
  return x;
}

int g_mem_arr[8];
int *g_mem_ptr = &g_mem_arr[0];

/*@
  assigns \nothing;
  ensures \separated(&g_mem_arr[0] + (0..2), &g_mem_arr[4] + (0..2));
  ensures \subset(&g_mem_arr[1] + (0..2), &g_mem_arr[0] + (0..7));
  ensures \separated((int *)0 + (0..2), (int *)0 + (4..6));
  ensures \subset((int *)0 + (1..300), (int *)0 + (0..305));
  ensures !\valid((int *)0 + (0..1));
  ensures \valid((int *)0 + (0..-1));
*/
int addr_range_checks(void) {
  return *g_mem_ptr;
}

/*@
  requires x == 5;
  assigns \nothing;
  ensures x + 1 == 6;
*/
int lin_letify_ground_check(int x) {
  /*@ check x + 1 == 7; */
  return x + 1;
}

/*@
  requires \valid(p);
  assigns \result \from p;
  ensures \result == p;
*/
int *ptr_id_assigns(int *p) {
  return p;
}

/*@
  requires \valid(p);
  assigns *p;
  ensures *p == \old(*p) + 1;
*/
int call_ptr_id_assigns(int *p) {
  int *q = ptr_id_assigns(p);
  *q = *q + 1;
  return *q;
}

/*@
  requires 0 <= a <= 100 && 0 <= b <= 100;
  assigns \nothing;
  ensures (a + b) * (a + b) >= a * a + b * b;
*/
int cache_alt_ergo_goal(int a, int b) {
  return a + b;
}
