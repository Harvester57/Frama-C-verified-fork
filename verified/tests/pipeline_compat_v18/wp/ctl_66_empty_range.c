/* Control #66: non-empty range addition and non-empty pointer-range assigns
   succeed on both stock and v18 Frama-C. */
/*@ check lemma range_add_ok: 5 \in ((1..3) + (2..4)); */

/*@ requires n == 2;
    assigns f_assigns_ok: *(p + (0 .. n - 1) + (0 .. 1)); */
void w_ok(int *p, int n) { *p = 1; }
