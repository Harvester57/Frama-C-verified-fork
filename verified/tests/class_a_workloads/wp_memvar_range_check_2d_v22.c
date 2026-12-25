/* Workload exercising Wp_qed_core_rocq.api_memvar_range_check_2d in
   plugins/wp/src/MemVar.ml (check_range_2d / range_check, issue #172).

   Run with:
     frama-c -no-unicode -wp -wp-prover none -wp-print wp_memvar_range_check_2d.c

   Both functions have unconditional postconditions (no matching requires) so
   the WP proof obligation directly exposes api_memvar_range_check_2d's verdict:
   - valid_row_slice: &a[1][0..2] inside int a[2][3]
     (api_memvar_range_check_2d 2 3 1 0 2 = true -> Prove: true).
   - oob_row_slice: &a[0][0..5] inside int a[2][3]
     (api_memvar_range_check_2d 2 3 0 0 5 = false -> Prove: false).
*/

int a[2][3];

/*@
  assigns \nothing;
  ensures \valid(&a[1][0..2]);
*/
int valid_row_slice(void) {
  return a[1][0];
}

/*@
  assigns \nothing;
  ensures \valid(&a[0][0..5]);
*/
int oob_row_slice(void) {
  return a[0][0];
}
