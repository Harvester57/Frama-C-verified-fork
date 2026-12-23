/* Genuine C99 + ACSL WP v20 workload exercising WP proof session JSON
   pre-validation via Wp_backend_core_rocq.api_parse_json.

   Target CLI:
     frama-c -no-unicode -wp -wp-prover script,qed \
       -wp-session wp_v20_session_script.session -wp-cache none \
       wp_v20_session_script.c
*/

/*@
  requires 0 <= k <= 2;
  assigns \nothing;
  ensures k * k - 3 * k + 2 == 0 || k == 0;
*/
int session_range_goal(int k) {
  return k;
}
