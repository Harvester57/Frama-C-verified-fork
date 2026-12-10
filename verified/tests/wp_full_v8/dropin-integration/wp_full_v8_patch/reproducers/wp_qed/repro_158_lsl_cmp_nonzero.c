/* Reproducer: wp/Cint.ml smp_cmp_with_lsl treats Sign_val.non_zero as > 0,
 * proving ((1 | x) << 1) <= ((1 | x) << 2) which is false at x = -2 (-2 > -4). */
/*@ lemma bad_lsl_cmp_nonzero: \forall integer x; ((1 | x) << 1) <= ((1 | x) << 2); */
