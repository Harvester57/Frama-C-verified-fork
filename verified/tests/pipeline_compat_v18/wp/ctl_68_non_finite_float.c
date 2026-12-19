/* Control #68: finite floating-point constants and arithmetic pass on both
   stock and v18 Frama-C without triggering non-finite float export paths. */
/*@ check lemma finite_f32_sub_ok: (float)4.5 - (float)1.5 == 3.0; */

/*@ ensures finite_add_ok: \result == 3.0; */
double finite_add_ok(void) {
  double a = 1.0;
  double b = 2.0;
  return a + b;
}
