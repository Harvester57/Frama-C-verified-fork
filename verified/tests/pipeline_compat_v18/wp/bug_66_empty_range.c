/* Bug #66: Vset.lift_add/lift_sub and Cvalues.shift_set combine ranges
   without checking non-emptiness, proving false set memberships and \valid. */
/*@ check lemma empty_plus_bad:  8 \in ((5..3) + (0..10));
    check lemma empty_minus_bad: -2 \in ((5..3) - (0..10));
    check lemma open_empty_bad:  0 \in ((..3) + (5..4)); */

/*@ requires n == 0;
    ensures sym_bad: 5 \in ((0 .. n - 1) + (0 .. 10)); */
void g(int n) {}

/*@ requires n == 0;
    requires \valid(p + (0 .. n - 1) + (0 .. 1));
    assigns \nothing; */
void w2(int *p, int n) {
  //@ check f_valid2: \valid(p);
}
