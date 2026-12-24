/* Genuine C99 + ACSL WP v20 workload exercising MemVal (+eva) and RegionAnalysis:
     - Wp_region_why3_core_rocq.api_memval_valid_base
     - Wp_region_why3_core_rocq.api_memval_init
     - Wp_region_why3_core_rocq.api_included
     - Wp_region_why3_core_rocq.api_region_included

   Target CLI:
     (1) frama-c -no-unicode wp_v20_eva_and_region.c -eva -then \
           -wp -wp-model +eva -wp-prover qed -wp-cache none
     (2) frama-c -no-unicode -wp -wp-model Typed+region \
           -wp-prover qed -wp-cache none wp_v20_eva_and_region.c
*/

/*@
  requires \valid(p + (0..3));
  requires \initialized(p + (0..3));
  requires \subset(p + (0..1), p + (0..3));
  assigns p[0];
  ensures \valid(p + (0..1));
  ensures \initialized(p + (0..1));
*/
int slice_update(int *p) {
  int v = p[0] + p[1];
  p[0] = 7;
  /*@ check \subset(p + (0..1), p + (0..3)); */
  return v;
}

volatile int g_eva_vol;
int g_eva_buf[4] = {1, 2, 3, 4};

/*@
  assigns \nothing;
  ensures \valid(&g_eva_buf[0]) && (x >= 0 || x < 0);
  ensures \initialized(&g_eva_buf[0]) && (x >= 0 || x < 0);
*/
int global_valid_only(int x) {
  (void)x;
  return g_eva_buf[0];
}

int main(void) {
  int buf[4] = {1, 2, 3, 4};
  /*@ assert \valid(buf + (0..3)); */
  /*@ assert \initialized(buf + (0..3)); */
  /*@ assert \subset(buf + (0..1), buf + (0..3)); */
  int r = slice_update(buf);
  int x = g_eva_vol;
  int g = global_valid_only(x);
  return r + buf[0] + g;
}
