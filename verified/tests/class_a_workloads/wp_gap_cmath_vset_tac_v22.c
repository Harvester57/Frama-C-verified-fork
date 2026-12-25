/* Workload exercising Wp_gap_core_rocq (api_cabs, api_pow_int_ok,
   api_pow_int, api_arctrig_domain_ok, api_vset_descr_is_empty,
   api_bitwised_mask, api_tac_range_covers).
   Run: frama-c -no-unicode -wp -wp-prover none -wp-auto wp:bitwised wp_gap_cmath_vset_tac.c */

/*@
  requires x >= 0;
  ensures \abs(-7) == 7;
  ensures \abs(3 * x) == 3 * \abs(x);
  ensures \pow(2.0, 0.0) == 1.0;
  ensures \pow(2.0, 1.0) == 2.0;
  ensures \pow(2.0, 3.0) == 8.0;
  ensures \sin(\asin(0.5)) == 0.5;
  ensures \cos(\acos(-0.5)) == -0.5;
*/
int test_cmath(int x) {
  return x;
}

/*@
  requires 0 <= a <= 4294967296LL && 0 <= b < 4294967296LL;
  requires (a & 0xFFFFFFFFLL) == (b & 0xFFFFFFFFLL);
  ensures a == b;
*/
int test_bitwised(long long a, long long b) {
  return (int)(a - b);
}

/*@
  requires \valid(p + (0..9));
  requires \valid(q);
  requires \separated(p + (0..9), q);
  assigns p[0..9];
  ensures \subset({ p + k | integer k; 0 <= k < 0 }, { q });
  ensures \subset({ p + k | integer k; 0 <= k < n && k < 0 }, { q });
*/
void test_vset(int *p, int *q, int n) {
  p[0] = 0;
}

/*@
  requires 0 <= k <= 3;
  ensures k * k <= 9;
*/
int test_range(int k) {
  return k * k;
}

int g_v22_ref;

/*@
  assigns g_v22_ref;
  ensures g_v22_ref == 1;
*/
void test_caveat_glob(void) {
  int *p = &g_v22_ref;
  *p = 1;
}
