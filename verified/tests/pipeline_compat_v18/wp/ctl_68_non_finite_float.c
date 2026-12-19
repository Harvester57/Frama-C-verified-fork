/* Control #68: non-finite float identity does not turn into Q.undef, and
   normal finite float arithmetic remains provable without const_float crash. */
/*@ check lemma ovf_f32_sub_ok: (float)1e39 - (float)1e39 == 0.0; */

/*@ ensures \result == 3.0; */
double finite_add_ok(void) {
  double a = 1.0;
  double b = 2.0;
  return a + b;
}
