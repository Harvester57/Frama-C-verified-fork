/* Reproducer: wp/Cint.ml smp_eq_with_lsl_cst proves (1 << k) != 0 for unconstrained k. */
/*@ lemma bad_lsl_cst_neg_shift: \forall integer k; (1 << k) != 0; */
