/* Genuine C99 + ACSL WP v20 workload exercising WP auto-tactic strategies:
     - wp:bittestrange -> Wp_backend_core_rocq.api_tac_bittest
     - wp:bitwised     -> Wp_backend_core_rocq.api_tac_bitwised
     - wp:replace      -> Wp_vc_core_rocq.api_tac_rewrite
     - wp:bitshift     -> Wp_backend_core_rocq.api_tac_shift,
                          Wp_vc_core_rocq.api_tac_shift_left,
                          Wp_vc_core_rocq.api_tac_shift_right
     - wp:range        -> Wp_vc_core_rocq.api_tac_range

   Target CLI:
     frama-c -no-unicode -wp \
       -wp-auto wp:bittestrange,wp:bitwised,wp:replace,wp:bitshift,wp:range \
       -wp-auto-depth 2 -wp-prover qed -wp-cache none wp_v20_auto_tactics.c
*/

/*@ axiomatic Uninterp {
      logic integer f_tag(integer x);
    }
*/

/*@
  requires 0 <= x <= 255;
  requires 0 <= y <= 255;
  assigns \nothing;
  ensures ((x & (1 << 1)) == 0) ==> ((x & 5) == (x & 7));
  ensures ((x & (1 << 2)) != 0) <==> (((x & 15) & (1 << 2)) != 0);
  ensures ((x & y) == (y & x));
*/
int tac_bit_props(int x, int y) {
  return (x & y);
}

/*@
  requires 0 <= a <= 2000 && 0 <= b <= 2000;
  requires (a & 1) == (b & 1) && (a & 2) == (b & 2) &&
           (a & 4) == (b & 4) && (a & 8) == (b & 8);
  assigns \nothing;
  ensures (a & 15) == (b & 15);
*/
int tac_bitwised_eq(int a, int b) {
  return (a & 15) - (b & 15);
}

/*@
  requires 0 <= x <= 2000;
  assigns \nothing;
  ensures (x << 2) >= 4 * x;
  ensures (x >> 2) <= (x / 4);
*/
unsigned int tac_shift_props(int x, unsigned int u) {
  return (unsigned int)(x << 2) + (unsigned int)(x >> 2) + (u >> 2);
}

/*@
  requires f_tag(a) == b;
  assigns \nothing;
  ensures f_tag(a) + 1 == b + 1;
*/
int tac_rewrite_prop(int a, int b) {
  return a + b;
}

/*@
  requires 0 <= k <= 3;
  assigns \nothing;
  ensures (k * k - 3 * k + 2 == 0) || (k == 0) || (k == 3);
*/
int tac_range_prop(int k) {
  return k;
}
