/* Control #66: empty range sums reduce to \empty and non-empty pointer-range
   assigns succeed. */
/*@ check lemma subset_empty_ok: \subset((5..3) + (0..10), \empty); */

/*@ requires n == 2;
    assigns f_assigns_ok: *(p + (0 .. n - 1) + (0 .. 1)); */
void w_ok(int *p, int n) { *p = 1; }
